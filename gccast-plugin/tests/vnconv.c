/* VN visit_nary_op CASE_CONVERT: (T) (a op b) valued by an available
   wider or sign-changed T (a) op T (b).  */
long c1 (int a, int b) { long u = (long) a + (long) b; int t = a + b; return u * (long) t; }
unsigned long c2 (unsigned a, unsigned b) { unsigned long u = (unsigned long) a + (unsigned long) b; unsigned t = a + b; return u ^ (unsigned long) t; }
void c3 (int a, int b, unsigned *p) { unsigned u = (unsigned) a * (unsigned) b; int t = a * b; p[0] = u; p[1] = (unsigned) t; }
unsigned long c4 (unsigned long x, unsigned long y) { unsigned a = x, b = y; unsigned long u = x - y; unsigned t = a - b; return u * (unsigned long) t; }
long c5 (int a) { long u = (long) a * 5; int t = a * 5; return u - (long) t; }
long c6 (int a, int b, int f) { long u = (long) a + (long) b; if (f) { int t = a + b; return (long) t * 3; } return u; }
