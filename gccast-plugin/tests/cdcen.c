/* pass_call_cdce: the EDOM-only path and the _FloatN variants.
   _Float16 sqrt: check_target_format fails for HFmode, so with a lhs
   use_internal_fn takes the EDOM-only path (.SQRT, then the library
   call when the result is a NaN) where the target has sqrthf2 (12.5's
   default apple-m1 with FP16; 15.2's default has none).  The other
   _FloatN functions use the argument range like their double forms
   (12.5: sqrt only).  */
_Float16 e1 (_Float16 x) { return __builtin_sqrtf16 (x); }
_Float16 e2 (_Float16 x, int c)
{
  _Float16 r = __builtin_sqrtf16 (x);
  if (c)
    r = r + x;
  return r;
}
/* no lhs: no argument range to test, the call stays */
void e3 (_Float16 x) { __builtin_sqrtf16 (x); }
_Float32 e4 (_Float32 x) { return __builtin_sqrtf32 (x); }
_Float64 e5 (_Float64 x) { return __builtin_sqrtf64 (x); }
_Float32x e6 (_Float32x x) { return __builtin_sqrtf32x (x); }
void e7 (_Float32 x) { __builtin_sqrtf32 (x); }
/* the call's value used after a store */
_Float16 e8 (_Float16 x, _Float16 *p)
{
  _Float16 r = __builtin_sqrtf16 (x);
  *p = x;
  return r * r;
}
#if __GNUC__ >= 15
void e9 (_Float32 x) { __builtin_logf32 (x); }
void e10 (_Float64 x) { __builtin_expf64 (x); }
void e11 (_Float32x x) { __builtin_acosf32x (x); }
void e12 (_Float32 x) { __builtin_coshf32 (x); }
void e13 (_Float64 x) { __builtin_log1pf64 (x); }
void e14 (_Float32 x) { __builtin_exp2f32 (x); }
void e15 (_Float64 x) { __builtin_sinhf64 (x); }
void e16 (_Float32 x) { __builtin_expm1f32 (x); }
#endif
