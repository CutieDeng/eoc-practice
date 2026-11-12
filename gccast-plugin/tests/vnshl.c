/* VN visit_nary_op (GCC >= 13): X << C takes the value of X * (1 << C)
   in a wrapping type.  */
void l1 (unsigned x, unsigned *p) { unsigned a = x * 4; unsigned b = x << 2; p[0] = a; p[1] = b; }
void l2 (unsigned x, unsigned *p) { unsigned b = x << 2; unsigned a = x * 4; p[0] = b; p[1] = a; }
unsigned l3 (unsigned x, unsigned y) { unsigned t = x << 3; unsigned u = t + y; return u * y; }
void l4 (int x, int *p) { int a = x * 4; int b = x << 2; p[0] = a; p[1] = b; }
void l5 (unsigned long x, unsigned long *p, unsigned long *q, int n) { for (int i = 0; i < n; i++) { p[i] = x << 5; q[i] = x * 32; } }
