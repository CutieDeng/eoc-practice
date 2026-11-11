/* pass_lim: invariant motion of statements.  */
void l1 (int *a, int x, int y, int n) { for (int i = 0; i < n; i++) a[i] = x * y + i; }
int l2 (int *p, int *q, int n) { int s = 0; for (int i = 0; i < n; i++) s += (p != q) + i; return s; }
int l3 (int *p, int n) { int s = 0; for (int i = 0; i < n; i++) s += *p + i; return s; }
int l4 (int *c, int x, int y, int n) { int s = 0; for (int i = 0; i < n; i++) if (c[i]) s += x * y; return s; }
void l5 (int *a, int x, int y, int n) { for (int i = 0; i < n; i++) a[i] = x / y; }
int l6 (int *c, int x, int y, int n) { int s = 0; for (int i = 0; i < n; i++) if (c[i]) s += x / y; return s; }
void l7 (unsigned *a, unsigned b, int *q, int n) { for (int i = 0; i < n; i++) if ((a[i] >> b) & 1) q[i] = 0; }
void l8 (int *a, int x, int n, int m) { for (int i = 0; i < n; i++) for (int j = 0; j < m; j++) { int t = a[j]; a[j] = t + x * i; } }
