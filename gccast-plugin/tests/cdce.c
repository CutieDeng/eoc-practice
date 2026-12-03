/* pass_call_cdce (tree-call-cdce.cc): a sqrt with a used result becomes
   .SQRT guarded by x u>= 0 with the library call on the error path; calls
   whose result is unused are shrink-wrapped into their error conditions
   (get_no_error_domain, pow with a constant or integer base) */
double g;
double d1 (double x) { return __builtin_sqrt (x); }
void d2 (double x) { __builtin_log (x); }
void d3 (double x) { __builtin_acos (x); }
double d4 (double x, double y) { double r = __builtin_sqrt (x); return r + y; }
double d5 (double x) { double r = __builtin_sqrt (x); g = r; return r; }
void d6 (double y) { __builtin_pow (2.0, y); }
void d7 (int i, double y) { __builtin_pow ((double) i, y); }
float d8 (float x) { return __builtin_sqrtf (x); }
void d9 (float x) { __builtin_expf (x); }
void d10 (double x) { __builtin_cosh (x); }
void d11 (unsigned char c, double y) { __builtin_pow ((double) c, y); }
