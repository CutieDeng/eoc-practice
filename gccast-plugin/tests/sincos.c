/* pass_cse_sincos: sin / cos / cexpi of one SSA name become one cexpi call */
double g;
double s1 (double x) { return __builtin_sin (x) + __builtin_cos (x); }
float s2 (float x) { return __builtin_sinf (x) * __builtin_cosf (x); }
double s3 (double x, int c) { double a = __builtin_sin (x); if (c) a += __builtin_cos (x); return a; }
double s4 (double x, int c) { double a = 0; if (c) a = __builtin_sin (x); else a = __builtin_cos (x); return a; }
double s5 (double x) { return __builtin_sin (x) + __builtin_sin (x) + __builtin_cos (x); }
double s6 (double y) { double x = y * 2.0; return __builtin_cos (x) - __builtin_sin (x); }
double s7 (double x) { double a = __builtin_sin (x); g = a; return a + __builtin_cos (x); }
long double s8 (long double x) { return __builtin_sinl (x) / __builtin_cosl (x); }
double s9 (double x, int c) { if (c) return __builtin_sin (x) * __builtin_cos (x); return 0.0; }
double s10 (double a, double b, int c) { double x = c ? a : b; return __builtin_sin (x) - __builtin_cos (x); }
double s11 (double x) { return __builtin_sin (x) * __builtin_sin (x); }
double s12 (double x, int c) { double r = __builtin_cos (x); if (c) r *= __builtin_sin (x); else r -= __builtin_sin (x); return r; }
double s13 (double x, int c) { double r = 1.0; if (c) r = __builtin_sin (x); return r + __builtin_cos (x); }
/* execute_cse_conv_1: the unrolled copies of (double) f merge into the first one */
double s14 (float f, double *a) { for (int n = 0; n < 2; n++) { double t = f; a[n] = t; } return __builtin_sin (f) + __builtin_cos (f); }
double s15 (float f, double *a) { for (int n = 0; n < 2; n++) { double t = f; a[n] = t; } return __builtin_sin (f); }
double s16 (float f, double *a, int c) { for (int n = 0; n < 2; n++) { double t = f; a[n] = t; } if (c) return __builtin_cos (f); return __builtin_sin (f); }
double s17 (float f, double *a, int c) { double s = 0; if (c) s = __builtin_sin (f); for (int n = 0; n < 2; n++) { double t = f; a[n] = t; } return s + __builtin_cos (f); }
double s18 (float f, double *a) { for (int n = 0; n < 2; n++) { double t = f; if (t > a[n]) a[n] = t; } return __builtin_sin (f) * __builtin_cos (f); }
double s19 (float f, double *a) { for (int n = 0; n < 3; n++) { double t = f; a[n] = t; } return __builtin_cos (f); }
/* an int to double FLOAT_EXPR is not a cast for gimple_assign_cast_p: both copies stay */
double s20 (int i, double *a) { for (int n = 0; n < 2; n++) { double t = i; a[n] = t; } return __builtin_sin (i) + __builtin_cos (i); }
