/* match.pd rules on floating-point constants (REAL_VALUE_TYPE): multiplication
   by -1, division by 1 and by a power of two, x - 0.0 (signed zeros keep
   x + 0.0), an integer converted to double compared with a constant, fabs
   compared with 0 (forwprop through fold_binary) */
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
