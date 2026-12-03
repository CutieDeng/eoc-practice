/* GCC >= 13 franges of float arithmetic (range-op-float rv_fold of PLUS,
   MINUS, MULT, RDIV with frange_arithmetic rounding) exported by DOM */
double a1 (double x) { double y = __builtin_fabs (x); return y + 1.0; }
double a2 (double x) { double y = __builtin_fabs (x); return y - 0.5; }
double a3 (double x) { double y = __builtin_fabs (x); return y * 3.0; }
double a4 (double x) { double y = __builtin_fabs (x); return y / 4.0; }
double a5 (double x) { double y = __builtin_fabs (x); return 1.0 / (y + 1.0); }
double a6 (double x) { return x * x; }
double a7 (double x, double z) { double y = __builtin_fabs (x); double w = __builtin_fabs (z); return y * w; }
double a8 (double x, int c) { double y = c ? 0.1 : 0.3; return y + 0.2; }
float a9 (float x) { float y = __builtin_fabsf (x); return y * 0.1f + 2.0f; }
double a10 (double x, double z) { double y = __builtin_fabs (x); return y - __builtin_fabs (z); }
double a11 (double x) { double y = __builtin_fabs (x) + 1.0; return 1.0 / y; }
double a12 (int c) { double y = c ? 1e308 : 1.5e308; return y * 10.0; }
double a13 (int c) { double y = c ? 3.0 : 5.0; double z = c ? 7.0 : 11.0; return y / z; }
double a14 (double x) { double y = __builtin_fabs (x); double z = y * y; return z - y; }
double a15 (double x) { return 1.0 / (__builtin_fabs (x) - 1.0); }
double a16 (int c) { double y = c ? 1e-300 : 2e-300; return y * 1e-20; }
double a17 (int c) { double y = c ? -3.0 : -2.0; return y * 1e-320; }
