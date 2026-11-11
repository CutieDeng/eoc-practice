/* ethread (backward jump threading, BT_NONE).  */
int t1 (int *p) { int x = *p; if (p) return x + 1; return 0; }
int t2 (int a, int b, int *q) { int x; if (a) { x = 1; *q = b; } else x = 0; if (x) return b * 3; return b + 7; }
int t3 (int a, int b, int *q) { int k; if (a > 10) { k = 1; *q = a; } else k = 2; switch (k) { case 1: return b * 5; case 2: return b - 9; default: return 0; } }
int t4 (int n, int *q, int *r) { int s = 0; for (int i = 0; i < n; i++) { int v = q[i]; if (v > 0) s += v; else s -= 1; if (v > 0) r[i] = s; } return s; }
int t5 (int *p, int c, int d) { int v = d; if (c) v = *p; if (p) return v * 2; return v + 3; }
unsigned t6 (unsigned a, unsigned b, unsigned *q) { unsigned x = a & 1; if (x) *q = b; if (x == 0) return b; return a; }
int t7 (int *p, int c, int d) { int x = d; if (c) x = *p; if (p) return x; return d + 1; }
