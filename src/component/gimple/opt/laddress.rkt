#lang racket/base

;; ============================================================
;; opt: pass_laddress (gcc/gimple-laddress.cc, the same in 12.5 and
;; 15.2), dump "laddress"
;; ============================================================
;;
;; An assignment `x = &REF` whose address is not invariant
;; (is_gimple_invariant_address) is lowered through get_inner_reference:
;; when REF has a variable offset, the offset (plus the constant byte
;; position, size_binop PLUS) is gimplified before the statement
;; (force_gimple_operand_gsi: temporaries in post-order, each a new SSA
;; name), so is the base address (build_fold_addr_expr of the inner
;; base), and the statement becomes `x = base p+ offset` (gsi_replace: a
;; new statement, no location).  An address with a constant offset is
;; left as it is.
;;
;; get_inner_reference: OFFSET starts at zero and collects, from the
;; outermost reference inwards, each COMPONENT_REF's DECL_FIELD_OFFSET
;; and each ARRAY_REF's (sizetype) (index - low bound) * element size
;; (size_binop: a zero / one operand is dropped, else fold_build2); the
;; DECL_FIELD_BIT_OFFSETs and MEM[&decl, off] offsets go to the bit
;; position; IMAGPART_EXPR adds the part's size.  A constant total offset
;; becomes part of the bit position (no offset).
;;
;; Not ported: BIT_FIELD_REF, a COMPONENT_REF with a variable field
;; offset (operand 2), negative bit positions (num_trailing_bits split).
;; ============================================================

(require "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../state.rkt"
         "../tree.rkt"
         "../gimple.rkt"
         "../cfg.rkt"
         (only-in "../gimplify.rkt" is-gimple-val)
         (only-in "../gimple-fold.rkt" is-gimple-invariant-address array-ref-low-bound array-ref-element-size)
         "mfn.rkt"
         "generic-fold.rkt"
         (only-in "simplify.rkt" fold-stmt-no-follow))

(provide laddress-pass)

(define (laddress-pass st0 fndecl cfg0)
  (define cfg (cfg-clear-messages cfg0))
  (define m (gcfg->mfn cfg))
  (with-gs (gs-set-fndecl st0 fndecl)
    (lambda ()
      (for* ([bb (in-pvector (cfg-bbs cfg))] [id (in-list (mfn-stmts m bb))])
        (define g (mfn-stmt m id))
        (when (and (gassign? g) (eq? (gassign-code g) 'addr_expr)
                   (not (is-gimple-invariant-address (gs) (gassign-rhs1 g))))
          (lower! m id g)))
      (mfn->gcfg m))))

;; size_binop for PLUS / MULT on sizetype trees
(define (size-binop code a b)
  (case code
    [(plus_expr) (cond [(integer-zerop a) b] [(integer-zerop b) a] [else (gf-build2 'plus_expr (sizetype (gs)) a b)])]
    [(mult_expr) (cond [(integer-onep a) b] [(integer-onep b) a] [else (gf-build2 'mult_expr (sizetype (gs)) a b)])]))

;; get_inner_reference: (values base bitpos offset-or-#f)
(define (get-inner-reference ref)
  (define st (gs))
  (define szt (sizetype st))
  (let loop ([e ref] [bitpos 0] [offset (icst szt 0)])
    (define (done base bitpos)
      (if (icst? offset)
          (values base (+ bitpos (* 8 (icst-val offset))) #f)
          (values base bitpos offset)))
    (case (tree-code e)
      [(component_ref)
       (define field (tree-operand e 1))
       (define foff (tree-attr field 'offset #f))
       (define boff (tree-attr field 'bit-offset #f))
       (loop (tree-operand e 0) (+ bitpos (if (icst? boff) (icst-val boff) 0))
             (if foff (size-binop 'plus_expr offset foff) offset))]
      [(array_ref array_range_ref)
       (define idx0 (tree-operand e 1))
       (define low (array-ref-low-bound st e))
       (define idx (if (integer-zerop low) idx0 (gf-build2 'minus_expr (tree-type idx0) idx0 low)))
       (define unit (array-ref-element-size st e))
       (loop (tree-operand e 0) bitpos
             (size-binop 'plus_expr offset (size-binop 'mult_expr (gf-convert szt idx) unit)))]
      [(realpart_expr view_convert_expr) (loop (tree-operand e 0) bitpos offset)]
      [(imagpart_expr)
       (define sz (type-attr st (tree-type e) 'size #f))
       (loop (tree-operand e 0) (+ bitpos (if (icst? sz) (icst-val sz) 0)) offset)]
      [(mem_ref)
       ;; MEM[&decl, off] hands back the decl
       (define p (tree-operand e 0))
       (if (eq? (tree-code p) 'addr_expr)
           (done (tree-operand p 0) (+ bitpos (* 8 (icst-val (tree-operand e 1)))))
           (done e bitpos))]
      [else (done e bitpos)])))

;; pass_laddress::execute on the statement ID
(define (lower! m id g)
  (define-values (base bitpos offset0) (get-inner-reference (tree-operand (gassign-rhs1 g) 0)))
  (when offset0
    (define bytepos (quotient bitpos 8))
    (define offset (if (zero? bytepos) offset0 (size-binop 'plus_expr offset0 (icst (sizetype (gs)) bytepos))))
    (define off (force-val-before! m id offset))
    (define b (force-val-before! m id (fold-addr base)))
    (mfn-replace! m id (gassign #f (hasheq) (gassign-lhs g) 'pointer_plus_expr b off #f))))

;; build_fold_addr_expr: MEM[p, 0] gives p; otherwise &BASE with its
;; pointer type registered in the state (the address stays in the IL as
;; an operand, so later passes look its type up)
(define (fold-addr base)
  (cond
    [(and (eq? (tree-code base) 'mem_ref) (integer-zerop (tree-operand base 1))) (tree-operand base 0)]
    [else
     (define-values (pt st1) (pointer-to (gs) (tree-type base)))
     (gs! st1)
     (make-tree 'addr_expr #:type pt #:ops (list base) #:attrs (list (cons 'constant #f)))]))

;; force_gimple_operand_gsi (SIMPLE, GSI_SAME_STMT): useless conversions
;; stripped at each level, the operands first, each temporary a new SSA
;; name whose assignment is folded (gimplify_modify_expr)
(define (force-val-before! m id e0)
  (define (val! x0)
    (define x (strip-useless-type-conversion (gs) x0))
    (cond
      [(is-gimple-val (gs) x) x]
      [else
       (define r
         (if (eq? (tree-code x) 'addr_expr)
             x
             (make-tree (tree-code x) #:type (tree-type x)
                        #:ops (for/list ([i (in-range (tree-operand-length x))]) (val! (tree-operand x i))))))
       (define n (let-values ([(n s) (make-ssa-name (gs) (tree-type x))]) (gs! s) n))
       (define g (case (gimple-rhs-class (gs) (tree-code r))
                   [(single) (gassign #f (hasheq) n (tree-code r) r #f #f)]
                   [(unary) (gassign #f (hasheq) n (tree-code r) (tree-operand r 0) #f #f)]
                   [else (gassign #f (hasheq) n (tree-code r) (tree-operand r 0) (tree-operand r 1) #f)]))
       (mfn-insert-before! m id (fold-stmt-no-follow (gs) g))
       n]))
  (val! e0))
