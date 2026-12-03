/* match.pd rules on floating-point constants (REAL_VALUE_TYPE): multiplication
   by -1, division by 1 and by a power of two, x - 0.0 (signed zeros keep
   x + 0.0), an integer converted to double compared with a constant, fabs
   compared with 0 (forwprop through fold_binary); GCC >= 13 franges of
   ABS_EXPR results and PHIs exported by DOM */
double k1 (double x) { double m = -1.0; return x * m; }
double k2 (double x) { double one = 1.0; return x / one; }
double k3 (double x) { double z = 0.0; return x - z; }
double k4 (double x) { double z = 0.0; return x + z; }
int k5 (int i) { double d = i; return d < 0.5; }
int k6 (unsigned char c) { double d = c; return d > 300.0; }
int k7 (double x) { double y = __builtin_fabs (x); return y < 0.0; }
float k9 (float x) { float z = 0.0f; return x - z; }
double k10 (double x) { double two = 2.0; return x / two; }
double k11 (double x) { double y = -x; return -y; }
double k14 (double x) { double y = __builtin_fabs (x); return -y; }
double k15 (double x, int c) { double y = c ? __builtin_fabs (x) : 2.0; return y; }
int k16 (double x, double z) { double y = __builtin_fabs (x); double w = y; if (w < z) return 1; return 0; }
float k17 (float x, int c) { float y = __builtin_fabsf (x); if (c) y = -y; return y; }
int k18 (double x, int c, double w) { double y = c ? __builtin_fabs (x) : 3.0; if (y < w) return 7; return y < -2.0; }
int k19 (double x, int c) { double y = c ? __builtin_fabs (x) : 3.0; int r = 0; if (c > 1) r = y >= -1.0; return r; }
double k20 (double x, double *p) { double y = __builtin_fabs (x); *p = y; return __builtin_copysign (*p, y); }
