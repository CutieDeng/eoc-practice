/* GCC >= 13 franges through the unordered comparisons (u< u<= u> u>= u==
   <> ord unord from __builtin_isless ... / isnan / isunordered): fold_range
   and op1_range / op2_range */
double u1 (double x) { if (__builtin_isless (x, 1.0)) return x + 1.0; return 0.0; }
double u2 (double x) { if (__builtin_isgreater (x, 2.0)) return x * 2.0; return x; }
double u3 (double x) { if (__builtin_islessequal (x, -1.0)) return -x; return 4.0; }
double u4 (double x) { if (__builtin_isgreaterequal (x, 0.5)) return x - 0.5; return 1.0; }
double u5 (double x) { if (__builtin_islessgreater (x, 3.0)) return 1.0; return x + 1.0; }
double u6 (double x) { if (__builtin_isnan (x)) return 0.0; return x + 2.0; }
double u7 (double x, double y) { if (__builtin_isunordered (x, y)) return 1.0; return x * y; }
int u8 (double x) { double y = __builtin_fabs (x); return __builtin_isless (y, -1.0); }
int u9 (double x) { double y = __builtin_fabs (x) + 1.0; return __builtin_isgreaterequal (y, 0.5); }
double u10 (double x) { if (!__builtin_isless (x, 1.0)) return x - 1.0; return 7.0; }
double u11 (double x) { if (!__builtin_isnan (x) && x > 0.0) return x * 3.0; return 0.0; }
int u12 (double x) { if (x > 0.0) return __builtin_isnan (x); return 5; }
double u13 (double x) { if (__builtin_isgreaterequal (1.0, x)) return x + 4.0; return 0.0; }
double u14 (double z, double x) { double y = __builtin_fabs (z); if (__builtin_isless (y, x)) return x - 1.0; return 0.0; }
