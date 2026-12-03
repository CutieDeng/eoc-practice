#lang racket/base

;; ============================================================
;; opt: tree-inline (gcc/tree-inline.cc optimize_inline_calls /
;; expand_call_inline) for the inline decisions of opt/ipa.rkt
;; ============================================================
;;
;; Blocks are walked forward and their statements backward
;; (gimple_expand_calls_inline); every call whose callee is in the plan
;; is expanded: the block is split before the call, the callee's blocks
;; are copied right after it in order (counts scaled by call count /
;; callee entry count, probabilities kept), SSA names of the body get
;; fresh versions (parameter default definitions become the arguments:
;; setup_one_parameter's SSA case), local declarations and labels are
;; copied, `return x` becomes `retvar = x` for an anonymous variable of
;; the return type (declare_return_variable) and the call is replaced
;; by `lhs = retvar`; return edges fall through to the block after the
;; call; the copied blocks are walked too, so a call the copy brings in
;; whose callee is in the plan (a nested decision) is expanded in the
;; same transform.  After all calls of the function, update_ssa renames
;; the new variables (one dominator walk: their SSA versions follow the
;; copied bodies' versions); it runs inside the CFG cleanup
;; (TODO_cleanup_cfg | TODO_update_ssa), after the control-flow pass and
;; before block merging and compact_blocks, so new PHIs follow the block
;; indices the inlining made.  Virtual operands: the copies get bare `.MEM`
;; operands (remap_gimple_stmt clears them), virtual PHIs are not copied,
;; the call's VDEF is released, and the same update_ssa renames the
;; virtual operand (rename_vops): existing virtual names and PHIs stay,
;; new PHIs first, then the copies' VDEFs in the dominator walk.  Copied
;; loops keep the callee's bounds and finite_p (copy_loop_info).  GCC 12.5
;; then rebuilds the guessed profile from the edge probabilities
;; (TODO_rebuild_frequencies) and fixup_cfg3 scales it back to the node
;; count; GCC 15.2 keeps the scaled copy.
;;
;; Not ported: statement folding of the copied body, debug binds,
;; non-register parameters needing initialization statements beyond a
;; plain copy, aggregate / by-reference returns, EH, abnormal edges,
;; static chains.
;; ============================================================

(require racket/list
         "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../state.rkt"
         (only-in "../builtin-fold.rkt" fold-object-size-call)
         "../tree.rkt"
         "../gimple.rkt"
         "../gimplify.rkt"
         "../cfg.rkt"
         "../ssa.rkt"
         "../print.rkt"
         "ssa-ops.rkt"
         (only-in "simplify.rkt" fold-stmt-no-follow)
         (only-in "profile.rkt" rebuild-frequencies record-count-max)
         (only-in "loop-bounds.rkt" loop-bound lbnd lbnd-upper lbnd-likely lbnd-estimate copy-loop-bound))

(provide inline-calls)

(define (scale-count v num den)
  (if (or (not v) (not num) (not den) (zero? den)) v (quotient (+ (* v num) (quotient den 2)) den)))

;; (values cfg locals st): inline every call to a callee in PLAN (hash
;; callee-uid -> (vector decl cfg locals)) within FNDECL's CFG
;; map-stmt-trees in walk_gimple_op's operand order, which decides the
;; order remap_ssa_name allocates names in: an assignment's right-hand
;; operands before its lhs, a call's function and arguments before its lhs
(define (map-stmt-trees/walk-order g f)
  (define (vops g*)
    (let* ([g* (if (stmt-vuse g) (stmt-set-flag g* 'vuse (f (stmt-vuse g))) g*)]
           [g* (if (stmt-vdef g) (stmt-set-flag g* 'vdef (f (stmt-vdef g))) g*)])
      g*))
  (cond
    [(gassign? g)
     (let* ([r1 (f (gassign-rhs1 g))] [r2 (f (gassign-rhs2 g))] [r3 (f (gassign-rhs3 g))] [lhs (f (gassign-lhs g))])
       (vops (gassign (gassign-loc g) (gassign-flags g) lhs (gassign-code g) r1 r2 r3)))]
    [(gcall? g)
     (let* ([fn (f (gcall-fn g))] [args (for/pvector ([x (in-pvector (gcall-args g))]) (f x))] [lhs (f (gcall-lhs g))])
       (vops (gcall (gcall-loc g) (gcall-flags g) lhs fn args (gcall-fntype g) (gcall-internal? g) (gcall-ecf g))))]
    ;; GIMPLE_SWITCH: the index, then the CASE_LABEL_EXPRs (default first),
    ;; whose LABEL_DECLs remap_decl replaces by the copies' labels
    [(gswitch? g)
     (let* ([idx (f (gswitch-index g))]
            [dflt (f (gswitch-default-case g))]
            [cases (for/pvector ([c (in-pvector (gswitch-cases g))]) (f c))])
       (gswitch (gswitch-loc g) (gswitch-flags g) idx dflt cases))]
    [else (map-stmt-trees g f)]))

;; CALL-OK?: the early inliner decides per call edge and does not expand
;; the calls the copied bodies bring in (it passes the original calls)
;; SSA-DUMP?: the pass has a dump file (pass_early_inline): update_ssa's
;; "Symbols to be put in SSA form" block is printed, the decl uids of the
;; new variables and of `.MEM' when a copied statement has memory operands
(define (inline-calls st0 fndecl cfg0 locals0 plan #:call-ok? [call-ok? (lambda (g) #t)] #:ssa-dump? [ssa-dump? #f])
  (define st (gs-set-fndecl st0 fndecl))
  (define new-vars '())                        ; declarations to put into SSA form afterwards, in creation order
  (define marked-vop #f)                       ; the bare `.MEM' a copy got, if any
  (define caller-vop-box #f)                   ; the current call's `.MEM' variable
  (define (current-caller-vop) caller-vop-box)
  (define locals locals0)
  (define cfg cfg0)
  (define stamp (cfg-next-stamp cfg0))
  (define (fresh-stamp!) (begin0 stamp (set! stamp (add1 stamp))))
  ;; gimple_vop (cfun): the caller's `.MEM`
  (define fn-vop
    (or (for/first ([p (in-list (decl-flag st fndecl 'default-defs '()))] #:when (ssa-virtual? (cdr p))) (ssa-name-var (cdr p)))
        (for*/first ([i (in-pvector (cfg-bbs cfg0))] [g (in-pvector (GBlock-stmts (cfg-block cfg0 i)))]
                     #:when (or (stmt-vuse g) (stmt-vdef g)))
          (ssa-name-var (or (stmt-vuse g) (stmt-vdef g))))))
  (define (stamped g) (stmt-set-flag g 'stamp (fresh-stamp!)))
  ;; a statement built here goes through the operand scanner
  ;; (gimple_regimplify_operands, update_stmt): a load or store gets bare
  ;; `.MEM' operands, renamed by update_ssa
  (define (with-bare-vops g)
    (define-values (vu? vd?) (stmt-vops st g))
    (cond
      [(or vu? vd?)
       (define vop (or fn-vop (current-caller-vop) (error 'inline "a memory statement without a virtual operand")))
       (set! marked-vop vop)
       (let* ([g (if vu? (stmt-set-flag g 'vuse vop) g)]
              [g (if vd? (stmt-set-flag g 'vdef vop) g)])
         g)]
      [else g]))
  (define copied-blocks (make-hasheqv))   ; the blocks copy_bb made (statements_to_fold)
  (define inlined? #f)
  ;; copy_loops / copy_loop_info: per inlined call, the callee's loops by
  ;; header with their bounds, and the block map
  (define loop-copies '())
  ;; copy_cfg_body: new_bb->loop_father = entry_block_map->loop_father
  ;; for every copy but the copied loops' headers and latches (copy_loops),
  ;; left for the cleanup's repair_loop_structures: copy -> the header of
  ;; the call site's loop, or 'root
  (define stale-father (make-hasheqv))

  (define (expand! bb k call)
    (define rec (hash-ref plan (decl-uid (gcall-fndecl call))))
    ;; the definition's declaration: a call before the definition refers
    ;; to the prototype's decl, whose DECL_ARGUMENTS are the prototype's
    ;; PARM_DECLs (the body and its default definitions use the
    ;; definition's)
    (define callee (vector-ref rec 0))
    (define ccfg (vector-ref rec 1))
    (define clocals (vector-ref rec 2))
    (define cdefault-defs (decl-flag st callee 'default-defs '()))
    (set! inlined? #t)
    ;; the call site's loop_father (stale when BB is itself a copy)
    (define site-father
      (or (hash-ref stale-father bb #f)
          (let-values ([(ls _b) (find-loops cfg (cfg-dom cfg))])
            (let ([l (loop-of ls bb)]) (if l (Loop-header l) 'root)))))
    ;; split before the call: RB starts with the call (split_block: RB
    ;; joins BB's loop_father)
    (define-values (rb c1) (split-block cfg bb k))
    (when (hash-ref stale-father bb #f) (hash-set! stale-father rb site-father))
    ;; statements_to_fold marks statements: the ones a nested expansion
    ;; moves out of a copied block stay marked
    (when (hash-ref copied-blocks bb #f) (hash-set! copied-blocks rb #t))
    (set! cfg (let-values ([(c) (remove-edge c1 bb rb)]) c))
    ;; the memory operands of the call
    (define call-vuse (stmt-vuse call))
    (define call-vdef (stmt-vdef call))
    ;; ---- declaration / SSA name maps
    (define decl-map (make-hasheqv))           ; callee decl uid -> caller tree
    (define name-map (make-hasheqv))           ; callee ssa version -> caller tree
    (define (callee-vop-var) (for/first ([p (in-list cdefault-defs)] #:when (ssa-virtual? (cdr p))) (ssa-name-var (cdr p))))
    (define caller-vop-var (and (or call-vuse call-vdef) (ssa-name-var (or call-vuse call-vdef))))
    (set! caller-vop-box caller-vop-var)
    ;; parameters: setup_one_parameter.  Every parameter gets a VAR_DECL
    ;; copy (copy_decl_to_var, chained into the inlined block's variables:
    ;; a local declaration until remove_unused_locals drops an unused one)
    ;; that the PARM_DECL maps to, so the callee's other SSA names of a
    ;; reassigned parameter take it as their variable.  In the SSA register
    ;; case the default definition maps to the argument; otherwise the
    ;; copy is initialized from the argument and put into SSA form after.
    ;; (The TREE_READONLY parameter without a default definition, mapped
    ;; straight to the argument, is not ported.)
    (define params (pvector->list (decl-arguments callee)))
    ;; the copies' order among the local declarations: 15.2 lists them
    ;; after the return variable in reverse parameter order, 12.5 in
    ;; parameter order (the dumps print the local declarations last first)
    (define pvars '())
    (define parm-copies '())                   ; the copies in parameter order
    (for ([p (in-list params)] [i (in-naturals)])
      (define arg (and (< i (pvector-length (gcall-args call))) (pvector-ref (gcall-args call) i)))
      (define dd (let ([x (assv (decl-uid p) cdefault-defs)]) (and x (cdr x))))
      (define-values (uid st1) (fresh-uid st))
      (set! st st1)
      (define var (make-tree 'var_decl #:type (tree-type p)
                             #:attrs (hash-set* (Tree-attrs p) 'uid uid 'context (cons 'function_decl (decl-uid fndecl)) 'used #t)))
      (hash-set! decl-map (decl-uid p) var)
      (set! pvars (cons var pvars))
      (unless (tree-this-volatile p) (set! parm-copies (append parm-copies (list var))))
      (cond
        [(and dd arg (is-gimple-reg st p) (or (ssa-name? arg) (is-gimple-min-invariant st arg)))
         (hash-set! name-map (ssa-name-version dd) arg)]
        ;; "If the value of argument is never used, don't care about
        ;; initializing it": a register parameter without a default
        ;; definition gets no init (only a debug bind, none at -g0); its
        ;; copy stays an unused local
        [(and (not dd) (is-gimple-reg st p) (optimize? st)) (void)]
        [else
         (set! new-vars (append new-vars (list var)))
         (when arg
           ;; insert_init_stmt: gimple_regimplify_operands scans the
           ;; operands; a store to (or load from) memory gets bare `.MEM'
           ;; operands, renamed by update_ssa
           (define init (stamped (with-bare-vops (gassign (gcall-loc call) (hasheq) var (tree-code arg) arg #f #f))))
           (set! cfg (set-block cfg (block-set-stmts (cfg-block cfg bb) (pvector-cons-right (GBlock-stmts (cfg-block cfg bb)) init)))))
         (when dd (hash-set! name-map (ssa-name-version dd) var))]))
    (for ([v (in-list (if (>= (gcc-major-version st) 15) (reverse pvars) pvars))])
      (set! locals (pvector-cons-right locals v)))
    ;; remap_blocks (remap_decls): a static VAR_DECL of the callee's blocks
    ;; can_be_nonlocal, is not remapped, and is added to the caller's
    ;; local declarations itself (not DECL_EXTERNAL), after the parameter
    ;; copies and before the return variable.  The blocks' variables are
    ;; taken in the order of the callee's local declarations (the same
    ;; order in the fixtures)
    (for ([d (in-pvector clocals)]
          #:when (and (tree-static d) (eq? (tree-code d) 'var_decl) (not (tree-attr d 'external #f))))
      (set! locals (pvector-cons-right locals d)))
    ;; return variable
    (define lhs (gcall-lhs call))
    (define ret-type (type-type st (tree-type callee)))
    (define retvar
      (cond
        [(or (not lhs) (void-type-p st ret-type)) #f]
        [else
         (define-values (uid st1) (fresh-uid st))
         (set! st st1)
         (define v (make-tree 'var_decl #:type ret-type
                              #:attrs (hasheq 'uid uid 'name #f 'artificial #t 'ignored #t 'used #t
                                              'context (cons 'function_decl (decl-uid fndecl)))))
         (set! locals (pvector-cons-right locals v))
         (set! new-vars (append new-vars (list v)))
         ;; declare_return_variable: the RESULT_DECL maps to the variable
         ;; (a body returning in memory stores to <retval> directly)
         (let ([res (decl-result callee)]) (when res (hash-set! decl-map (decl-uid res) v)))
         v]))
    ;; callee locals (add_local_variables: FOR_EACH_LOCAL_DECL is reversed)
    (for ([d (in-pvector (pvector-reverse clocals))])
      (unless (tree-static d)
        (define-values (uid st1) (fresh-uid st))
        (set! st st1)
        (define copy (make-tree 'var_decl #:type (tree-type d)
                                ;; copy_decl_no_change copies the current DECL_INITIAL:
                                ;; gimplify_decl_expr cleared it (a state override)
                                #:attrs (hash-set* (Tree-attrs d) 'uid uid 'context (cons 'function_decl (decl-uid fndecl))
                                                   'initial (decl-flag st d 'initial #f))))
        (hash-set! decl-map (decl-uid d) copy)
        (set! locals (pvector-cons-right locals copy))))
    ;; ---- block map
    (define cbbs (pvector->list (cfg-bbs ccfg)))
    (define bb-map (make-hasheqv))
    (hash-set! bb-map ENTRY bb)
    (hash-set! bb-map EXIT rb)
    (define num (prof-count cfg bb))
    (define den (prof-count ccfg ENTRY))
    (define rbs (box '()))                     ; callee return blocks (preds of EXIT)
    (define-values (cls _cb) (find-loops ccfg (cfg-dom ccfg)))
    (define kept-father                        ; copy_loops sets these copies' loop_father
      (for*/hasheqv ([l (in-list cls)]
                     [b (in-list (cons (Loop-header l) (if (= 1 (length (Loop-latches l))) (Loop-latches l) '())))])
        (values b #t)))
    (set! loop-copies
          (cons (cons (let ([ls cls])
                        (for/list ([l (in-list ls)])
                          (list (Loop-header l) (loop-bound st callee (Loop-num l))
                                (and (memv (Loop-num l) (decl-flag st callee 'finite-loops '())) #t))))
                      bb-map)
                loop-copies))
    (for/fold ([after bb]) ([cb (in-list cbbs)])
      (define-values (nb c) (create-bb cfg (pvector-empty) after))
      (set! cfg c)
      (hash-set! bb-map cb nb)
      (unless (hash-ref kept-father cb #f) (hash-set! stale-father nb site-father))
      ;; an uninitialized call count (early inlining) leaves the copies uninitialized
      ;; profile_count::apply_scale keeps a precise zero
      (define cnt (and num (if (prof-count-zero? ccfg cb) 'zero (scale-count (prof-count ccfg cb) num den))))
      (when (and cnt (GCfg-profile cfg))
        (define pf (GCfg-profile cfg))
        (set! cfg (cfg-set-profile cfg (GProf (intmap-set (GProf-counts pf) nb cnt) (GProf-probs pf)))))
      nb)
    ;; copy_loops: a new loop per callee loop, numbered in a preorder walk
    ;; of the callee's loop tree whose children follow the inner list
    ;; (flow_loop_tree_node_add prepends: the latest-numbered first)
    (let walk ([parent #f])
      (for ([l (in-list (sort (filter (lambda (c) (eqv? (Loop-parent c) parent)) cls) > #:key Loop-num))])
        (define latch (and (= 1 (length (Loop-latches l))) (hash-ref bb-map (car (Loop-latches l)))))
        (define-values (_n c) (loops-add cfg (hash-ref bb-map (Loop-header l)) #:latch latch))
        (set! cfg c)
        (walk (Loop-num l))))
    ;; ---- tree remapping
    (define (remap-decl d)
      (define uid (decl-uid d))
      (cond
        [(hash-ref decl-map uid #f) => values]
        [(eq? (tree-code d) 'result_decl)
         (error 'inline "the callee's RESULT_DECL without a return variable (no lhs) is not ported")]
        [(eq? (tree-code d) 'label_decl)
         (define-values (nuid st1) (fresh-uid st))
         (set! st st1)
         (define l (make-tree 'label_decl #:type (tree-type d)
                              #:attrs (hash-set* (hash-remove (Tree-attrs d) 'label-uid) 'uid nuid 'context (cons 'function_decl (decl-uid fndecl)))))
         (hash-set! decl-map uid l)
         l]
        [else d]))
    (define (remap t)
      (cond
        [(not t) #f]
        [(eq? (tree-code t) 'ssa_name)
         (define v (ssa-name-version t))
         (cond
           [(hash-ref name-map v #f) => values]
           ;; remap_gimple_stmt clears the copied virtual operands: the
           ;; statement gets bare `.MEM` operands, renamed by update_ssa
           [(ssa-virtual? t) (let ([v (or fn-vop caller-vop-var (ssa-name-var t))]) (set! marked-vop v) v)]
           [else
            (define var (ssa-name-var t))
            (define-values (n st1)
              (cond
                [(and var (not (and (var-p var) (decl-flag st var 'artificial #f) (decl-flag st var 'ignored #f) (not (decl-name var)))))
                 (make-ssa-name st (remap-decl var))]
                [else (make-ssa-name st (tree-type t) #:name (tree-attr t 'identifier #f))]))
            (set! st st1)
            ;; remap_ssa_name: a default definition stays one in the caller
            ;; (set_ssa_default_def; the zero initialization of a name in
            ;; an abnormal PHI is not ported)
            (define dd? (and (ssa-name-var n) (for/or ([p (in-list cdefault-defs)]) (eqv? (ssa-name-version (cdr p)) v))))
            (define n* (if dd? (tree-set-attr n 'default-def #t) n))
            (when dd?
              (set! st (set-decl-flag st fndecl 'default-defs
                                      (append (decl-flag st fndecl 'default-defs '()) (list (cons (decl-uid (ssa-name-var n*)) n*))))))
            (hash-set! name-map v n*)
            n*])]
        [(decl-p st t) (remap-decl t)]
        [(pvector-empty? (tree-ops t)) t]
        [else (tree-set-ops t (for/pvector ([o (in-pvector (tree-ops t))]) (remap o)))]))
    (define (remap-stmt g)
      (cond
        [(greturn? g)
         (define rv (greturn-retval g))
         (cond
           [(and retvar rv (not (eq? (tree-code rv) 'result_decl))
                 (not (and (ssa-name? rv) (ssa-name-var rv) (eq? (tree-code (ssa-name-var rv)) 'result_decl))))
            (define r (remap rv))
            ;; remap_gimple_stmt builds `retvar = val' (operands scanned: an
            ;; aggregate store gets bare `.MEM' operands)
            (stamped (with-bare-vops (gassign (greturn-loc g) (hasheq) retvar (tree-code r) r #f #f)))]
           [else #f])]
        [(glabel? g) (stamped (glabel (glabel-loc g) (hasheq) (remap-decl (glabel-label g))))]
        [else
         (define g1 (map-stmt-trees/walk-order g remap))
         (define g2 (cond
                      [(gassign? g1)
                       ;; a GIMPLE_SINGLE_RHS keeps gimple_assign_rhs_code = TREE_CODE (rhs1)
                       (if (eq? (gimple-rhs-class st (gassign-code g1)) 'single)
                           (gassign (gassign-loc g1) (gassign-flags g1) (gassign-lhs g1) (tree-code (gassign-rhs1 g1)) (gassign-rhs1 g1) #f #f)
                           g1)]
                      [else g1]))
         (stamped g2)]))
    ;; ---- copy blocks: the statements (copy_bb, block order); the PHIs
    ;; follow once the edges exist (copy_phis_for_bb), so a PHI result a
    ;; statement uses is named at that use
    (for ([cb (in-list cbbs)])
      (define nb (hash-ref bb-map cb))
      (define b (cfg-block ccfg cb))
      ;; remap-stmt allocates names: evaluate once per statement
      (define stmts* (for/fold ([acc (pvector-empty)]) ([g (in-pvector (GBlock-stmts b))])
                       (define g* (remap-stmt g))
                       (if g* (pvector-cons-right acc g*) acc)))
      ;; copy_bb marks every copied statement for folding
      (hash-set! copied-blocks nb #t)
      (set! cfg (set-block cfg (block-set-stmts (cfg-block cfg nb) stmts*)))
      (for ([g (in-pvector stmts*)] #:when (glabel? g))
        (define-values (st1 c1) (assign-label-uid st cfg (glabel-label g)))
        (set! st st1)
        (set! cfg (register-label c1 (glabel-label g) nb))))
    ;; ---- edges
    (define (copy-edges src)
      (for ([e (in-pvector (cfg-succs ccfg src))])
        (define d (GEdge-dest e))
        (define nsrc (hash-ref bb-map src))
        (define ndest (hash-ref bb-map d))
        (define flags0 (GEdge-flags e))
        (define flags (if (and (= d EXIT) (zero? (bitwise-and flags0 (bitwise-ior EDGE-TRUE-VALUE EDGE-FALSE-VALUE))))
                          (bitwise-ior flags0 EDGE-FALLTHRU) flags0))
        (define-values (_new c) (make-edge cfg nsrc ndest flags))
        (set! cfg c)
        (define pr (if (= src ENTRY) 134217728 (prof-prob ccfg src d)))
        ;; before profile_estimate (early inlining) the caller's counts and
        ;; probabilities are uninitialized; the copied edges still get the
        ;; callee's probabilities
        (when (and pr (not (GCfg-profile cfg)) (GCfg-profile ccfg))
          (set! cfg (cfg-set-profile cfg (GProf intmap-empty (hash)))))
        (when (and pr (GCfg-profile cfg))
          (define pf (GCfg-profile cfg))
          (set! cfg (cfg-set-profile cfg (GProf (GProf-counts pf) (hash-set (GProf-probs pf) (cons nsrc ndest) pr)))))))
    (copy-edges ENTRY)
    (for ([cb (in-list cbbs)]) (copy-edges cb))
    ;; copy_phis_for_bb, block order: the result, then the arguments in the
    ;; copied block's predecessor order (FOR_EACH_EDGE over new_bb->preds,
    ;; the edge copying above decides it); stamps in add_phi_arg order
    (for ([cb (in-list cbbs)])
      (define nb (hash-ref bb-map cb))
      (define b (cfg-block ccfg cb))
      (unless (pvector-empty? (GBlock-phis b))
        (define preds (cfg-preds cfg nb))
        (define inv (for/hasheqv ([cb2 (in-list (cons ENTRY cbbs))]) (values (hash-ref bb-map cb2) cb2)))
        (define phis
          ;; (virtual PHIs are not copied)
          (for/pvector ([ph (in-pvector (GBlock-phis b))] #:unless (ssa-virtual? (gphi-result ph)))
            (define res (remap (gphi-result ph)))
            (define args
              (for/pvector ([p (in-pvector preds)])
                (define old-src (hash-ref inv p))
                (define a (or (for/first ([a (in-pvector (gphi-args ph))] #:when (= (car a) old-src)) a)
                              (error 'inline "a PHI has no argument for a copied predecessor")))
                (cons p (remap (cdr a)))))
            (define-values (g* n) (restamp #f (gphi (gphi-loc ph) (hasheq) (gphi-var ph) res args) stamp))
            (set! stamp n)
            g*))
        (set! cfg (set-block cfg (block-set-phis (cfg-block cfg nb) phis)))))
    ;; ---- the call becomes lhs = retvar (or disappears)
    (define rb-block (cfg-block cfg rb))
    (define rest (GBlock-stmts rb-block))      ; the call is first
    (define replacement
      (and lhs retvar (stamped (with-bare-vops (gassign (gcall-loc call) (hasheq) lhs 'var_decl retvar #f #f)))))
    ;; flag_stack_reuse: a parameter copy that is not a GIMPLE register
    ;; is clobbered before the call statement (gsi_insert_before, in
    ;; parameter order), and a non-register return variable after the
    ;; `lhs = retvar' that replaces it (gsi_insert_after; the return
    ;; variable here is never the return slot or the lhs itself), each
    ;; with bare `.MEM' operands for update_ssa
    (define (clobber-of v)
      (define vop (or fn-vop caller-vop-var (error 'inline "a clobber without a virtual operand")))
      (set! marked-vop vop)
      (stamped (gassign (gcall-loc call) (hasheq 'vuse vop 'vdef vop) v 'constructor (build-clobber (tree-type v)) #f #f)))
    (define parm-clobbers
      (for/list ([v (in-list parm-copies)] #:unless (is-gimple-reg st v)) (clobber-of v)))
    (define ret-clobber
      (and replacement (not (tree-this-volatile retvar)) (not (is-gimple-reg st retvar)) (clobber-of retvar)))
    (set! cfg (set-block cfg (block-set-stmts rb-block
                                              (let* ([tail (for/pvector ([g (in-pvector rest)] [i (in-naturals)] #:when (> i 0)) g)]
                                                     [tail (if ret-clobber (pvector-cons-left tail ret-clobber) tail)]
                                                     [tail (if replacement (pvector-cons-left tail replacement) tail)])
                                                (for/fold ([t tail]) ([c (in-list (reverse parm-clobbers))]) (pvector-cons-left t c))))))
    ;; unlink_stmt_vdef + release_ssa_name of the call's VDEF; its users
    ;; get the reaching memory state from update_ssa
    (when (and call-vdef (ssa-name? call-vdef))
      (set! st (ssa-queue-release st (ssa-name-version call-vdef)))))

  ;; optimize_inline_calls: blocks forward (new blocks follow the split block), statements backward
  (let walk ([bb (bb-next cfg ENTRY)])
    (when (and bb (not (= bb EXIT)))
      (let stmts-loop ([k (sub1 (pvector-length (GBlock-stmts (cfg-block cfg bb))))])
        (when (>= k 0)
          (define g (pvector-ref (GBlock-stmts (cfg-block cfg bb)) k))
          (when (and (gcall? g) (gcall-fndecl g) (hash-ref plan (decl-uid (gcall-fndecl g)) #f) (call-ok? g))
            (expand! bb k g))
          (stmts-loop (sub1 k))))
      (walk (bb-next cfg bb))))
  ;; fold_marked_statements (last, statements_to_fold): a depth-first walk
  ;; from ENTRY over an edge stack; in the blocks created by inlining
  ;; (index >= the old last_basic_block) every marked statement goes
  ;; through fold_stmt (no SSA edges followed; assignments and conditions:
  ;; the builtin call folding is not ported), a changed one gets a new
  ;; stamp (update_stmt)
  (when inlined?
    (define first (last-basic-block cfg0))
    (define visited (make-hasheqv))
    (let loop ([stack (list (bb-next cfg ENTRY))])
      (unless (null? stack)
        (define dest (car stack))
        (cond
          [(or (= dest EXIT) (hash-ref visited dest #f)) (loop (cdr stack))]
          [else
           (hash-set! visited dest #t)
           (when (>= dest first)
             (define b (cfg-block cfg dest))
             (when (hash-ref copied-blocks dest #f)
               (define stmts*
                 (for/pvector ([g (in-pvector (GBlock-stmts b))])
                   (define g0 (fold-object-size st (fold-stmt-no-follow st g)))
                   ;; gimple_fold_call: an arithmetic-overflow call whose
                   ;; arguments became known
                   (define g1 (if (gcall? g0)
                                  (let-values ([(a st1) (fold-arith-overflow-call st g0)]) (if (and a (eq? st1 st)) a g0))
                                  g0))
                   (if (equal? g1 g) g (stamped g1))))
               (set! cfg (set-block cfg (block-set-stmts b stmts*)))))
           (loop (append (reverse (for/list ([e (in-pvector (cfg-succs cfg dest))]) (GEdge-dest e))) (cdr stack)))]))))
  (cond
    [(not inlined?) (values cfg0 locals0 st0)]
    [else
     ;; the copied loops keep the callee's iteration bounds and finite_p
     ;; (copy_loop_info; finite_p is the 'finite-loops flag); loops are
     ;; matched by header before the CFG cleanup renumbers the blocks (loop
     ;; numbers stay)
     (define-values (cloops _b) (find-loops cfg (cfg-dom cfg)))
     (define stb
       (for*/fold ([st st]) ([lc (in-list (reverse loop-copies))] [hb (in-list (car lc))])
         (define nh (hash-ref (cdr lc) (car hb) #f))
         (define l (and nh (for/first ([l (in-list cloops)] #:when (= (Loop-header l) nh)) l)))
         (define b (cadr hb))
         (define st1 (if (and l (or (lbnd-upper b) (lbnd-likely b) (lbnd-estimate b))) (copy-loop-bound st fndecl (Loop-num l) b) st))
         (define fl (decl-flag st1 fndecl 'finite-loops '()))
         (if (and l (caddr hb) (not (memv (Loop-num l) fl)))
             (set-decl-flag st1 fndecl 'finite-loops (cons (Loop-num l) fl))
             st1)))
     ;; TODO_cleanup_cfg | TODO_update_ssa
     ;; (cleanup_tree_cfg runs the SSA update between its control-flow
     ;; pass and the block merging, before compact_blocks: the new PHIs
     ;; follow the block indices the inlining made)
     ;; cleanup_tree_cfg ends with repair_loop_structures (LOOPS_NEED_FIXUP
     ;; from copy_cfg_body): flow_loops_find re-inserts every loop in RPO
     (define-values (cfg2 st2)
       (let-values ([(c s) (parameterize ([current-loop-father-override (lambda (b) (hash-ref stale-father b #f))])
         (cleanup-tree-cfg stb cfg print-cond-rhs
                         #:after-pre
                         (lambda (st c _pre)
                           (define-values (c1 st1) (update-ssa-vars st fndecl c new-vars #:vop fn-vop))
                           ;; update_ssa marks the bare decls among the SSA operands: register
                           ;; variables, not aggregate copies
                           (values (if ssa-dump? (ssa-update-messages c1 (append (if marked-vop (list marked-vop) '()) (filter (lambda (v) (is-gimple-reg st v)) new-vars))) c1)
                                   st1))))])
         (values (loops-rerank c) s)))
     ;; GCC 12.5: TODO_rebuild_frequencies (a guessed profile is
     ;; re-estimated from the edge probabilities, every count of the
     ;; function recomputed); GCC 15 no longer requests it here
     (define-values (cfg3 st3)
       ;; (profile_status != PROFILE_ABSENT: the caller had a profile before
       ;; inlining; at early inlining it has none)
       (if (and (< (gcc-major-version st2) 13) (GCfg-profile cfg0) (GCfg-profile cfg2))
           (let-values ([(c s) (rebuild-frequencies st2 fndecl cfg2 #:force? #t)]) (values (cfg-set-profile cfg2 (GCfg-profile c)) s))
           (values cfg2 st2)))
     ;; then fixup_cfg3's execute_fixup_cfg scales every count by the node
     ;; count (the ENTRY count before inlining) over the rebuilt ENTRY count
     ;; and sets ENTRY to the node count (a no-op without the rebuild)
     (define entry0 (prof-count cfg0 ENTRY))
     (define entry1 (prof-count cfg3 ENTRY))
     (define cfg4
       (cond
         [(and (exact-positive-integer? entry0) (exact-positive-integer? entry1) (not (= entry0 entry1)) (GCfg-profile cfg3))
          (define pf (GCfg-profile cfg3))
          (cfg-set-profile cfg3 (GProf (for/fold ([m (GProf-counts pf)]) ([(k v) (in-intmap (GProf-counts pf))])
                                         (intmap-set m k (cond [(= k ENTRY) entry0]
                                                               [(exact-integer? v) (scale-count v entry0 entry1)]
                                                               [else v])))
                                       (GProf-probs pf)))]
         [else cfg3]))
     ;; update_max_bb_count after the inlining (and after the rescaling)
     ;; the inlining reset the escaped solution (pt_solution_reset): no
     ;; points-to information until the next pass_build_alias
     (values cfg4 locals (set-decl-flag (if (GCfg-profile cfg4) (record-count-max st3 fndecl cfg4) st3) fndecl 'pta #f))]))

;; update_ssa's dump with symbols to rename: every block of the dominator
;; tree from ENTRY is updated
(define (ssa-update-messages cfg syms)
  (define lbb (last-basic-block cfg))
  (define c (add1 (pvector-length (cfg-bbs cfg))))
  (define pct (number->string (inexact->exact (round (/ (* c 100) lbb)))))
  (for/fold ([cfg cfg])
            ([l (list "" "Symbols to be put in SSA form"
                      (format "{ ~a}" (apply string-append (for/list ([d (in-list (sort syms < #:key decl-uid))]) (format "D.~a " (decl-uid d)))))
                      "Incremental SSA update started at block: 0"
                      (format "Number of blocks in CFG: ~a" lbb)
                      (format "Number of blocks to update: ~a (~a~a%)" c (make-string (max 0 (- 3 (string-length pct))) #\space) pct)
                      "" "")])
    (cfg-add-message cfg l)))

;; fold_stmt of an inlined __builtin_object_size call with an ADDR_EXPR
;; argument (builtin-fold.rkt fold-object-size-call); SSA pointers stay
;; for the objsz pass
(define (fold-object-size st g) (or (fold-object-size-call st g) g))
