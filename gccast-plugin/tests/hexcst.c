/* REAL_CST values read from the plugin's hexadecimal text: conversions of
   constants (fix_trunc, float, float <-> double), signs of constants
   (tree_expr_nonnegative_p), zero initializers, -x < C */
int h1 (void) { double d = 2.75; return (int) d; }
int h2 (void) { double d = -1e30; return (int) d; }
double h3 (void) { int i = 7; return (double) i; }
float h4 (void) { int i = 16777217; return (float) i; }
float h5 (void) { double d = 0.1; return (float) d; }
double h6 (void) { float f = 0.1f; return (double) f; }
double h7 (double x) { double c = 2.0; return __builtin_copysign (x, c); }
double h8 (double x) { double c = -0.0; return __builtin_copysign (x, c); }
struct S { double a, b; };
void h9 (struct S *p) { struct S s = { 0.0, 0.0 }; *p = s; }
void h10 (struct S *p) { struct S s = { -0.0, 0.0 }; *p = s; }
int h11 (double x) { return -x < 2.0; }
unsigned h12 (void) { double d = 3e9; return (unsigned) d; }
