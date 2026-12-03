#lang racket/base

;; ============================================================
;; opt: the -O1 early pass sequence (doc/roadmap.md 7.1)
;; ============================================================
;;
;; (o1-passes st) -> list of (list stage-name pass remove-unused-locals?)
;;   pass : st fndecl cfg -> (values cfg st)
;;   remove-unused-locals? : the pass asks for TODO_remove_unused_locals
;; in GCC's dump order for the dump's GCC version.  A pass that is not
;; ported yet but changes nothing on the fixtures is the identity (its
;; dump must still equal the previous one, which the -O1 test checks);
;; the roadmap table says which ones.
;; ============================================================

(require racket/list
         (only-in "math-opts.rkt" expand-pow)
         (only-in "cdce.rkt" cdce-pass)
         "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../state.rkt"
         "../tree.rkt"
         "../cfg.rkt"
         (only-in "../ssa.rkt" ssa-names-in-version-order)
         "ccp.rkt"
         "forwprop.rkt"
         "vn.rkt"
         "dse.rkt"
         "dce.rkt"
         "profile.rkt"
         "pure-const.rkt"
         "modref.rkt"
         "pointer-query.rkt"
         "phiopt.rkt"
         "cselim.rkt"
         "release-ssa.rkt"
         "addresses-taken.rkt"
         "stdarg.rkt"
         "sccopy.rkt"
         "uncprop.rkt"
         "fixup-cfg.rkt"
         (only-in "pta.rkt" compute-pta)
         (only-in "ifcombine.rkt" ifcombine-pass)
         "loops.rkt"
         "ch.rkt"
         "dom.rkt"
         "copyprop.rkt"
         "reassoc.rkt"
         "loop-pipeline.rkt"
         "sccp.rkt"
         "ivcanon.rkt"
         "cunroll.rkt"
         "einline.rkt"
         "sra.rkt"
         "sprintf.rkt"
         "ivopts.rkt"
         "switchlower.rkt"
         "sink.rkt"
         "objsz.rkt"
         (only-in "../print.rkt" print-cond-rhs)
         (only-in "simplify.rkt" fold-stmt-no-follow)
         (only-in "slsr.rkt" slsr-pass)
         (only-in "threadbackward.rkt" ethread)
         (only-in "mergephi.rkt" mergephi)
         (only-in "lim.rkt" lim-pass)
         (only-in "laddress.rkt" laddress-pass)
         (only-in "ssa-ops.rkt" stmt-real-uses stmt-has-side-effects?)
         "../../../driver/dominance/dom.rkt")

(provide note-loops o1-skip-passes late-passes o1-passes identity-pass ealias pass-name pass-fn pass-prunes-locals? pass-enabled? run-pass)
;; record that DECL's loop array has a real loop (see has-loops? below)
(define (note-loops st decl cfg)
  (if (function-has-loops? cfg) (set-decl-flag st decl 'had-loops #t) st))
(define pass-name car)
(define pass-fn cadr)
(define pass-prunes-locals? caddr)
;; the pass's gate for one function (a pass without a gate always runs;
;; a pass whose gate fails neither runs nor prints a dump)
(define (pass-gate p) (and (pair? (cdddr p)) (cadddr p)))
(define (pass-enabled? p st decl cfg) (let ([g (pass-gate p)]) (or (not g) (g st decl cfg))))

;; execute_one_pass for one function: the pass, then the SSA free list
;; bookkeeping of execute_todo.  A pass that records its releases
;; (ssa-queue-release, in release order) is taken as is; the versions that
;; disappeared without being recorded are queued in descending order (the
;; order of a bottom-up dead-code walk, which is what the passes that do
;; not record do on the fixtures).  release_ssa empties the free list.
(define (live-versions cfg)
  (for/hasheqv ([n (in-pvector (ssa-names-in-version-order cfg))] #:unless (tree-attr n 'default-def #f))
    (values (ssa-name-version n) #t)))
;; ... plus the default definitions in the function's ssa_default_def
;; table (get_or_create_ssa_default_def: kept even when unused, never
;; released by the pass)
(define (live-versions/defaults st decl cfg)
  (for/fold ([h (live-versions cfg)]) ([p (in-list (decl-flag st decl 'default-defs '()))])
    (hash-set h (ssa-name-version (cdr p)) #t)))
;; o1-skip-passes (default: O1_SKIP_PASSES="ivopts ..."): the named passes
;; leave the function unchanged, so the stages before an unported case can
;; still be compared with GCC's dumps
(define o1-skip-passes
  (make-parameter (let ([v (getenv "O1_SKIP_PASSES")]) (if v (map string->symbol (regexp-split #rx"[ ,]+" v)) '()))))
(define (run-pass p st decl cfg)
  (if (memq (pass-name p) (o1-skip-passes)) (values cfg st) (run-pass* p st decl cfg)))
(define (run-pass* p st decl cfg)
  (when (getenv "O1_DEBUG_FREE")
    (eprintf "## ~a ~a free=~s queue=~s\n" (pass-name p) (tree-attr decl 'name "?")
             (decl-flag st decl 'ssa-free '()) (decl-flag st decl 'ssa-free-queue '())))
  (when (getenv "NITER_DEBUG")
    (eprintf "@@ ~a ~a ~s\n" (pass-name p) (tree-attr decl 'name "?")
             (for/list ([(k v) (in-hash (decl-flag st decl 'loop-bounds (hasheqv)))]) (cons k v))))
  (define before (live-versions cfg))
  (define log (box (hash)))
  ;; the dominator son order recorded by a CFG cleanup is this pass's only
  (define-values (cfg1 st1) (parameterize ([ssa-pass-log log] [replace-uses-folder fold-stmt-no-follow])
                              ((pass-fn p) (set-decl-flag st decl 'dom-sons #f) decl cfg)))
  ;; GCC keeps CDI_DOMINATORS across passes: the son order a CFG cleanup
  ;; left (computed in update_ssa, then updated in place) survives until a
  ;; pass frees it.  'dom-sons-kept = (shape . sons) is this pass's
  ;; recorded tree, else the previous one while the CFG shape is unchanged;
  ;; #f after a pass that frees the dominators unconditionally (ccp: do_ssa_ccp
  ;; ends with free_dominance_info) or changes the CFG without recording.
  ;; A consumer without it computes the tree afresh.
  (define shape1 (cfg-shape cfg1))
  (define kept
    (cond
      [(decl-flag st1 decl 'dom-sons #f) => (lambda (sons) (cons shape1 sons))]
      [(memq (pass-name p) '(ccp1 ccp2 ccp3 ccp4)) #f]
      [(let ([k (decl-flag st decl 'dom-sons-kept #f)]) (and k (equal? (car k) shape1) k)) => values]
      [else #f]))
  (define st2 (set-decl-flag (gs-set-fndecl st1 decl) decl 'dom-sons-kept kept))
  (cond
    [(eq? (pass-name p) 'release_ssa) (values cfg1 (ssa-clear-free st2))]
    [else
     (define after (live-versions/defaults st2 decl cfg1))
     (define queued (ssa-free-queue st2))
     ;; the CFG cleanup's releases (merged PHIs, removed blocks) and the
     ;; pass's own, in the order they happened (FREE_SSANAMES_QUEUE); a
     ;; version is released once
     (define cleanup-released
       (for/fold ([acc '()] #:result (reverse acc)) ([v (in-list (reverse (hash-ref (unbox log) 'released '())))])
         (if (or (memv v queued) (memv v acc) (hash-ref after v #f)) acc (cons v acc))))
     ;; a queued version takes the place of its queueing (a removed
     ;; statement's definition registered for the SSA update is released
     ;; by update_ssa), a cleanup-only one that of its removal
     (define wanted (append (reverse queued) cleanup-released))
     (define ordered
       (let* ([chrono (for/fold ([acc '()] #:result (reverse acc)) ([ev (in-list (reverse (hash-ref (unbox log) 'events '())))])
                        (define v (cdr ev))
                        (if (and (not (memv v acc))
                                 (if (eq? (car ev) 'queued) (memv v queued) (memv v cleanup-released)))
                            (cons v acc)
                            acc))])
         (append chrono (for/list ([v (in-list wanted)] #:unless (memv v chrono)) v))))
     (define st2b (for/fold ([st (set-decl-flag st2 decl 'ssa-free-queue '())]) ([v (in-list ordered)])
                    (parameterize ([ssa-pass-log #f]) (ssa-queue-release st v))))
     (define queued2 (ssa-free-queue st2b))
     ;; names that disappeared without being recorded, the ones this pass
     ;; created included, in descending order
     (define candidates (remove-duplicates (append (hash-keys before) (hash-ref (unbox log) 'allocated '()))))
     (define unrecorded
       (sort (for/list ([v (in-list candidates)] #:unless (or (hash-ref after v #f) (memv v queued2))) v) >))
     (define st3 (for/fold ([st st2b]) ([v (in-list unrecorded)]) (ssa-queue-release st v)))
     (values cfg1 (ssa-flush-free st3))]))

;; pass_adjust_alignment (12.5 and 15.2): every automatic local's
;; DECL_ALIGN raised to LOCAL_ALIGNMENT (under !flag_conserve_stack),
;; kept as the 'align declaration flag (the import has no DECL_ALIGN:
;; TYPE_ALIGN stands for it).  12.5 AARCH64_EXPAND_ALIGNMENT: an array,
;; union or record type aligned below 64 bits gets 64; 15.2
;; aarch64_stack_alignment: an aggregate of at most 32 bits aligned below
;; 32 gets 32, otherwise one aligned below 64 gets 64
(define (adjust-alignment-pass st fndecl cfg)
  (define locals (decl-flag st fndecl 'local-decls (pvector-empty)))
  (values (cfg-clear-messages cfg)
          (for/fold ([st st]) ([v (in-pvector locals)])
            (cond
              [(not (eq? (tree-code v) 'var_decl)) st]
              [(or (tree-attr v 'static #f) (tree-attr v 'external #f)) st]   ; is_global_var
              [else
               (define ty (tree-type v))
               (define align (or (decl-flag st v 'align #f) (type-attr st ty 'align #f) 8))
               (define size (let ([z (type-attr st ty 'size #f)]) (if (and z (eq? (tree-code z) 'integer_cst)) (integer-cst-value z) 0)))
               (define new
                 (cond
                   [(< (gcc-major-version st) 13)
                    (if (and (memq (type-code st ty) '(array_type union_type record_type)) (< align 64)) 64 align)]
                   [(not (memq (type-code st ty) '(array_type union_type record_type qual_union_type))) align]
                   [(and (< align 32) (<= size 32)) 32]
                   [(< align 64) 64]
                   [else align]))
               (if (> new align) (set-decl-flag st v 'align new) st)]))))

;; a pass without effect: a fresh dump_file, nothing else
(define (identity-pass st fndecl cfg) (values (cfg-clear-messages cfg) st))

;; TODO_update_address_taken (execute_function_todo, after the CFG
;; cleanup): in todo_flags_finish (or a pass's returned todo), and in
;; todo_flags_start, where its dump lines come before the pass's own
(define ((todo-address-taken f) st decl cfg)
  (define-values (cfg1 st1) (f st decl cfg))
  (update-addresses-taken st1 decl cfg1))
(define ((todo-address-taken-start f) st decl cfg)
  (define-values (cfg1 st1) (update-addresses-taken st decl (cfg-clear-messages cfg)))
  (define-values (cfg2 st2) (f st1 decl (cfg-clear-messages cfg1)))
  (values (for/fold ([c (for/fold ([c (cfg-clear-messages cfg2)]) ([m (in-pvector (GCfg-messages cfg1))]) (cfg-add-message c m))])
                    ([m (in-pvector (GCfg-messages cfg2))])
            (cfg-add-message c m))
          st2))

;; pass_build_ealias: points-to analysis is not ported; GCC >= 13 prints
;; the constraint solver's progress lines for every function
;; (solve_constraints, `if (dump_file)`), GCC 12 also dumps the
;; constraints and the points-to sets (not reproduced)
(define (ealias st fndecl cfg)
  (define lines
    '("" "Collapsing static cycles and doing variable substitution" "Building predecessor graph"
      "Detecting pointer and location equivalences" "Rewriting constraints and unifying variables"
      "Uniting pointer but not location equivalent variables" "Finding indirect cycles" "Solving graph"))
  (values (for/fold ([c (cfg-clear-messages cfg)]) ([l (in-list lines)]) (cfg-add-message c l))
          (compute-pta (gs-set-fndecl st fndecl) fndecl cfg)))

;; pass_early_inline: opt/einline.rkt
(define (einline st fndecl cfg) (early-inline st fndecl cfg))

(define (o1-passes st)
  (define major (gcc-major-version st))
  (define (p name fn [locals? #f]) (list name fn locals?))
  (append
   (list (p 'fixup_cfg2 fixup-cfg-pass) (p 'einline einline) (p 'early_objsz early-objsz-pass) (p 'ccp1 (todo-address-taken ccp))
         (p 'forwprop1 forwprop)
         (p 'ethread ethread)
         (p 'esra early-sra)
         (p 'ealias ealias))
   (if (>= major 13) (list (p 'phiprop1 identity-pass)) '())
   (list (p 'fre1 fre)
         (p 'mergephi1 mergephi)
         (p 'dse1 dse)
         ;; pass_cd_dce, remove_unused_locals since GCC 15
         (p 'cddce1 dce (>= major 15))
         (p 'phiopt1 (phiopt #t))
         (p 'iftoswitch identity-pass))
   (if (>= major 14) (list (p 'sccopy1 sccopy)) '())
   (list (p 'profile_estimate profile-estimate) (p 'local-pure-const1 local-pure-const) (p 'modref1 modref) (p 'release_ssa release-ssa 'start))))

;; all_optimizations (after the IPA stage): the instances ported so far,
;; in GCC's order.  fixup_cfg3 = pass_fixup_cfg right after the inline
;; transform (whose own fixup / cleanup the harness runs before).
(define (late-passes st)
  (define major (gcc-major-version st))
  (define (p name fn [locals? #f] #:gate [gate #f]) (list name fn locals? gate))
  ;; the sub-passes of pass_tree_loop
  (define (lp name fn [locals? #f]) (p name fn locals? #:gate in-loop-pipeline?))
  ;; gate_loop: number_of_loops counts the slots of the loop array, a
  ;; deleted loop's included ('had-loops: the function had a loop when
  ;; its CFG was built or after its inline transform)
  (define (has-loops? st decl cfg) (or (function-has-loops? cfg) (decl-flag st decl 'had-loops #f)))
  (define (ccp2 st fndecl cfg) (ccp st fndecl cfg #:nonzero? #t))
  (append
   (list (p 'fixup_cfg3 fixup-cfg3-pass) (p 'adjust_alignment adjust-alignment-pass)
         ;; pass_all_optimizations: pass_strip_predict_hints (late, no dump file) before ccp2
         (p 'strip_predict_hints2 strip-predict-hints-late)
         (p 'ccp2 (todo-address-taken ccp2)) (p 'objsz1 objsz-pass)
         (p 'waccess2 identity-pass))
   (if (>= major 14) (list (p 'rebuild_frequencies1 rebuild-frequencies)) '())
   (list (p 'backprop identity-pass)
         (p (if (>= major 13) 'phiprop2 'phiprop) identity-pass)
         (p 'forwprop2 forwprop) (p 'alias ealias) (p 'retslot identity-pass) (p 'fre3 fre) (p 'mergephi2 mergephi)
         (p 'dse2 dse) (p 'dce2 dce (>= major 15))
         (p 'stdarg stdarg-pass 'start) (p 'cdce cdce-pass)   ; stdarg: TODO_remove_unused_locals at start
         ;; pass_cselim: loop_optimizer_init (LOOPS_NORMAL) re-creates the simple
         ;; latches, then conditional store elimination (cselim.rkt)
         (p 'cselim cselim-pass) (p 'copyprop1 copyprop) (p 'ifcombine ifcombine-pass) (p 'mergephi3 mergephi)
         (p 'phiopt2 (phiopt #f))
         (p 'ch2 ch-pass) (p 'cplxlower1 identity-pass))
   (if (>= major 14) (list (p 'bitintlower1 identity-pass)) '())
   (list (p 'sra (todo-address-taken-start identity-pass)) (p 'dom2 (dom-pass* #t))
         (p 'copyprop2 copyprop) (p 'reassoc1 (reassoc-pass #t)) (p 'dce3 dce) (p 'forwprop3 forwprop)
         (p 'phiopt3 (phiopt #f)) (p 'ccp3 (todo-address-taken ccp2))
         ;; pass_expand_pow (GCC 15) / pass_cse_sincos (before): the pow / powi expansion
         ;; they provide PROP_gimple_opt_math (canonicalize_math_p)
         (p (if (>= major 15) 'pow 'sincos) opt-math-pass) (p 'laddress laddress-pass)
         ;; pass_lim: loop_optimizer_init (LOOPS_NORMAL), invariant motion
         (p 'lim2 (lim-pass #f)) (p 'walloca2 identity-pass)
         (p 'sink1 (sink-pass #f)) (p 'dse3 dse) (p 'dce4 dce) (p 'fix_loops identity-pass)
         ;; pass_tree_loop: gate_loop (the function has a loop)
         (p 'loop loop-pass #:gate has-loops?)
         (lp 'loopinit (todo-address-taken-start loop-init-pass)) (lp 'sccp sccp-pass) (lp 'cddce2 dce) (lp 'ivcanon ivcanon-pass) (lp 'copyprop3 copyprop) (lp 'cunroll cunroll-pass)
         ;; pass_lim (lim4): in the loop pipeline
         (lp 'ivopts ivopts-pass) (lp 'lim4 (lim-pass #t)) (lp 'loopdone loop-done-pass)
         ;; pass_tree_no_loop: the functions that never had a loop
         (p 'no_loop no-loop-pass #:gate not-in-loop-pipeline?)
         ;; pass_lower_vector_ssa: TODO_cleanup_cfg
         (p 'veclower21 lower-vector-ssa-pass) (p 'switchlower1 switchlower-pass))
   (if (>= major 15) (list (p 'sincos sincos-pass)) '())
   (list (p 'reassoc2 (reassoc-pass #f)) (p 'slsr slsr-pass) (p 'dom3 (dom-pass* #f)) (p 'strlen1 (printf-pass loops-normal-pass))
         (p 'ccp4 (todo-address-taken ccp2)) (p 'wrestrict identity-pass) (p 'dse5 dse))
   (if (>= major 15)
       (list (p 'dce7 (todo-address-taken dce) #t) (p 'forwprop4 forwprop) (p 'sink2 (sink-pass #t)) (p 'phiopt4 (phiopt #f))
             (p 'fab1 identity-pass) (p 'cddce3 dce) (p 'sccopy2 sccopy))
       (list (p 'cddce3 (todo-address-taken dce)) (p 'forwprop4 forwprop) (p 'sink2 (sink-pass #t)) (p 'phiopt4 (phiopt #f))
             (p 'fab1 identity-pass) (p 'dce7 dce)))
   (list (p 'crited1 crited)
         (p 'local-pure-const2 (lambda (st fndecl cfg) (local-pure-const st fndecl cfg #:after-inlining? #t))) (p 'modref2 (lambda (st fndecl cfg) (modref st fndecl cfg #:after-inlining? #t))) (p 'uncprop1 uncprop)
         (p 'nrv identity-pass) (p 'isel identity-pass) (p 'waccess3 waccess-late)
         ;; pass_cleanup_cfg_post_optimizing: TODO_remove_unused_locals
         (p 'optimized cleanup-post-optimizing #t))))

;; pass_split_crit_edges: split_critical_edges ()
(define (crited st fndecl cfg)
  (split-edges-for-insertion (gs-set-fndecl st fndecl) (cfg-clear-messages cfg) #:for-insertion? #f))

;; pass_waccess (late): the warnings are not ported; the dump is the
;; pass instance's pointer_query counters (pointer-query.rkt)
(define (waccess-late st fndecl cfg)
  (define-values (lines st1) (waccess-pointer-query (gs-set-fndecl st fndecl) fndecl cfg))
  (values (for/fold ([c (cfg-clear-messages cfg)]) ([l (in-list lines)]) (cfg-add-message c l)) st1))

;; execute_cleanup_cfg_post_optimizing: execute_fixup_cfg, cleanup_tree_cfg,
;; cleanup_dead_labels (group_case_labels changes nothing on the fixtures)
(define (fixup-cfg3-pass st fndecl cfg)
  (define-values (c1 s1) (fixup-cfg-pass st fndecl cfg))
  (values c1 (record-node-count s1 fndecl c1)))
(define (cleanup-post-optimizing st fndecl cfg)
  (define-values (c1 s1) (fixup-cfg-pass st fndecl (scale-to-node-count st fndecl cfg)))
  (define-values (c2 s2) (cleanup-tree-cfg (gs-set-fndecl s1 fndecl) c1 print-cond-rhs))
  (values (cleanup-dead-labels s2 c2) s2))

;; pass_cse_sincos (12.5: with the pow / powi expansion) / pass_expand_pow
;; (15.2: the expansion only) (opt/math-opts.rkt); properties_provided
;; PROP_gimple_opt_math
(define (opt-math-pass st fndecl cfg)
  (define-values (c1 s1) (expand-pow st fndecl (cfg-clear-messages cfg) #:sincos? (< (gcc-major-version st) 15)))
  (values c1 (set-decl-flag s1 fndecl 'gimple-opt-math #t)))
;; pass_cse_sincos (15.2): the sin / cos / cexpi CSE only
(define (sincos-pass st fndecl cfg)
  (expand-pow st fndecl (cfg-clear-messages cfg) #:pow? #f #:sincos? #t))

;; a pass whose only effect is TODO_cleanup_cfg
;; pass_lower_vector_ssa: no vector operations to lower here; it
;; provides PROP_gimple_lvec (canonicalize_math_after_vectorization_p)
(define (lower-vector-ssa-pass st fndecl cfg)
  (cleanup-pass (set-decl-flag st fndecl 'gimple-lvec #t) fndecl cfg))
(define (cleanup-pass st fndecl cfg)
  (cleanup-tree-cfg (gs-set-fndecl st fndecl) (cfg-clear-messages cfg) print-cond-rhs))

;; pass_sink_code: opt/sink.rkt

;; a pass whose only visible effect on the fixtures is loop_optimizer_init (LOOPS_NORMAL)
(define (loops-normal-pass st fndecl cfg)
  (normalize-loops/st (gs-set-fndecl st fndecl) (cfg-clear-messages cfg)))
