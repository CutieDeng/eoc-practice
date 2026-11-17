/* Shared GENERIC nodes: the C front end reuses the lvalue of `x op= y`
   (copied by unshare_body before gimplification) and wraps side effects
   of an lvalue in SAVE_EXPRs (evaluated once).  */
struct S { int x; unsigned bits[4]; };

void s1 (unsigned *a, int n) { a[n / 32] |= 1u << (n % 32); }
void s2 (struct S *p) { p->x *= 3; }
void s3 (struct S *p, int n) { p->bits[n & 3] ^= 5u; }
int s4 (int *a, int i) { a[i++] += 3; return i; }
void s5 (int **pp) { *(*pp)++ += 1; }
int s6 (struct S *p, int i) { p[i++].x -= 2; return i; }
