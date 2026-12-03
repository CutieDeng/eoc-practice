/* lower_stmt fold_stmt of built-in calls (gimple-low.cc): gimple_simplify
   without following SSA edges, then gimple_fold_builtin */
double c1 (double x) { return __builtin_copysign (x, 1.0); }
double c2 (double x) { return __builtin_copysign (x, -2.0); }
double c4 (double x) { return __builtin_pow (x, 1.0); }
double c5 (double x) { return __builtin_fmax (x, x); }
double c6 (double x, double y) { return __builtin_copysign (__builtin_fabs (x), y); }
int c7 (unsigned x) { return __builtin_popcount (x & 1); }
double c8 (double x) { return __builtin_fabs (__builtin_fabs (x)); }
float c9 (float x) { return __builtin_copysignf (x, 3.0f); }
double c10 (double x) { return __builtin_trunc (__builtin_trunc (x)); }
int c11 (double x) { return __builtin_isnan (x); }
double c12 (double x) { return __builtin_copysign (-x, x); }
