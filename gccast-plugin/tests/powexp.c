/* pow / powi expansion (tree-ssa-math-opts.cc: pass_expand_pow in GCC 15,
   pass_cse_sincos in GCC 12): integer exponents in [-1, 2] of pow, any
   constant powi exponent within powi_cost, (-1)^n */
double e1 (double x) { return __builtin_pow (x, 2.0); }
double e2 (double x) { return __builtin_pow (x, -1.0); }
double e3 (double x) { return __builtin_pow (x, 3.0); }
double e4 (double x) { return __builtin_powi (x, 5); }
double e5 (double x) { return __builtin_powi (x, -3); }
double e6 (double x) { return __builtin_powi (x, 13); }
double e7 (int n) { return __builtin_powi (-1.0, n); }
float e8 (float x) { return __builtin_powif (x, 6); }
double e9 (double x) { return __builtin_powi (x, 0); }
double e10 (double x, double y) { return __builtin_pow (x, 2.0) + __builtin_pow (y, 2.0); }
double e11 (double x) { return __builtin_powi (x, 300); }
float e12 (float x) { return __builtin_powf (x, 2.0f); }
