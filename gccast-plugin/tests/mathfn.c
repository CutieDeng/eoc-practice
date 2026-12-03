/* math built-ins under -fmath-errno: the "fn spec" ".C" of their function
   type (builtin-attrs.def ATTR_ERRNOCONST_NOTHROW_LEAF_LIST): modref's
   "Writes errno", and calls that write errno only around other memory */
double g;
int gi;
double m1 (double x, double e) { return __builtin_pow (__builtin_fabs (x), e); }
double m2 (double x) { return __builtin_tan (x); }
double m3 (double x) { return __builtin_exp (x) + __builtin_log (x); }
double m4 (double x) { g = 1.0; double y = __builtin_cbrt (x); return y + g; }
double m5 (double x, double *p) { *p = 2.0; double y = __builtin_sin (x); return y + *p; }
int m6 (double x) { gi = 3; (void) __builtin_cos (x); return gi; }
double m7 (double x) { double y = __builtin_atan2 (x, 1.0); g = y; return __builtin_atan2 (x, 1.0); }
float m8 (float x) { return __builtin_expf (x) * __builtin_logf (x); }
double m9 (double x) { double a = __builtin_fmod (x, 3.0); double b = __builtin_fmod (x, 3.0); return a - b; }
double m10 (double x, int c) { double y = c ? __builtin_fabs (x) : 2.0; return __builtin_fmax (y, 1.0) + __builtin_cbrt (y); }
