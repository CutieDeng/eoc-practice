/* reassoc2: rewrite_expr_tree_parallel (width 2) on chains of four or
   more operands.  */
unsigned p1 (unsigned a, unsigned b, unsigned c, unsigned d) { return a + b + c + d; }
unsigned p2 (unsigned *a) { return a[0] + a[1] + a[2] + a[3] + a[4]; }
unsigned p3 (unsigned *a, unsigned x) { return a[0] * a[1] * x * a[2] * a[3] * a[4]; }
int p4 (int *a) { return a[0] & a[1] & a[2] & a[3] & a[4] & a[5]; }
unsigned p5 (unsigned *a, unsigned *b, unsigned *c, unsigned *d, unsigned *e, int n) { unsigned t = 0; for (int i = 0; i < n; i++) t = t + a[i] + b[i] + c[i] + d[i] + e[i]; return t; }
unsigned p6 (unsigned a, unsigned b, unsigned c, unsigned d) { return a + b - d - c; }
unsigned p7 (unsigned *a, unsigned x) { return a[0] + 3 + a[1] + x + a[2] + a[3] + a[4] + a[5] + a[6]; }
unsigned p8 (unsigned *a, unsigned *b, unsigned *c, unsigned *d, int n) { unsigned s = 0, u = 1; for (int i = 0; i < n; i++) { s = s + u + a[i] + b[i] + c[i] + d[i]; u = u * 3; } return s; }
unsigned p9 (unsigned *a, unsigned *b, unsigned *c, unsigned *d, unsigned *e, int n) { unsigned s = 0, t = 0; for (int i = 0; i < n; i++) { s = s + t + a[i] + b[i] + c[i] + d[i]; t = e[i]; } return s; }
