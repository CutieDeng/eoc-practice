/* match.pd: x + x -> x * 2 on operands that become equal in the
   pipeline.  */
unsigned x1 (int a, int b) { unsigned u = (unsigned) a * (unsigned) b; int t = a * b; return u + (unsigned) t; }
void x2 (unsigned long x, unsigned long *p, int n) { for (int i = 0; i < n; i++) p[i] = (x << 5) + (x * 32) + i; }
unsigned x3 (unsigned a, unsigned b) { unsigned c = a; if (b) c = a; return a + c; }
int x4 (int *p) { int b = *p; int c = *p; return b + c; }
double x5 (double *p) { double b = *p; double c = *p; return b + c; }
