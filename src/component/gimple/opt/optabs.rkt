#lang racket/base

;; ============================================================
;; opt: the aarch64 optabs behind direct_internal_fn_supported_p
;; ============================================================
;;
;; (ifn-supported? st ifn mode) -> bool: whether the direct internal
;; function IFN ("POPCOUNT", "CTZ", ...) has an expander for MODE ("QI",
;; "SI", "DF", ...) whose condition holds for the default target
;; (TARGET_SIMD and TARGET_FLOAT on, TARGET_CSSC off), read from
;; config/aarch64/aarch64.md of the release:
;;   clz<mode>2, ctz<mode>2, ffs<mode>2      GPI [SI DI], condition ""
;;   popcount<mode>2   12.5: GPI, TARGET_SIMD
;;                     15.2: ALLI [QI HI SI DI],
;;                           TARGET_CSSC ? bitsize >= 32 : TARGET_SIMD
;;   copysign<mode>3   GPF [SF DF]
;;   btrunc (frint)    GPF_F16 [HF SF DF], TARGET_FLOAT
;;   clrsb<mode>2      GPI
;;   parity            no expander
;; Vector modes are not modelled.  The vendored source is the FSF
;; release; the Darwin compilers come from the aarch64-darwin branch,
;; whose aarch64.md patterns these are.
;; ============================================================

(require "../state.rkt")
(provide ifn-supported? ifn-ecf)

(define (ifn-supported? st ifn mode)
  (define v15? (>= (gcc-major-version st) 15))
  (case ifn
    [("CLZ" "CTZ" "FFS" "CLRSB") (and (member mode '("SI" "DI")) #t)]
    [("POPCOUNT") (and (member mode (if v15? '("QI" "HI" "SI" "DI") '("SI" "DI"))) #t)]
    [("COPYSIGN") (and (member mode '("SF" "DF")) #t)]
    [("TRUNC") (and (member mode '("HF" "SF" "DF")) #t)]
    ;; sqrt<mode>2 (GPF_F16: HF only with TARGET_FP_F16INST).  The 12.5
    ;; compiler defaults to -mcpu=apple-m1 with armv8.4-a and FP16
    ;; (__ARM_FEATURE_FP16_SCALAR_ARITHMETIC); 15.2's default has no FP16
    [("SQRT") (and (member mode (if v15? '("SF" "DF") '("HF" "SF" "DF"))) #t)]
    [("PARITY") #f]
    [else 'unknown]))

;; internal_fn_flags of the integer internal functions (internal-fn.def):
;; ECF_CONST | ECF_NOTHROW
(define (ifn-ecf ifn)
  (cond
    [(member ifn '("CLZ" "CTZ" "FFS" "CLRSB" "POPCOUNT" "PARITY")) 65]
    ;; DEF_INTERNAL_FLT_FLOATN_FN (COPYSIGN, ECF_CONST, ...): ECF_CONST | ECF_LEAF
    [(equal? ifn "COPYSIGN") 1025]
    [else #f]))
