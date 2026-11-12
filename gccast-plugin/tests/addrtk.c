int g (int);
int u1 (int f) { int a = 0; int *p = &a; if (f) p = &a; *p = 5; g (a); return *p; }
int u2 (int f) { int a = f; int *p = &a; return *p + 1; }
int u3 (int x) { int *p = &x; *p = *p + 1; return x; }
int u4 (int n) { int s = 0; int *ps = &s; for (int i = 0; i < n; i++) { *ps = *ps + i; g (i); } return s; }
struct P { int x, y; };
int u5 (int f, int i) { int arr[4]; int *q = arr; q[0] = f; q[1] = f + 1; return arr[i & 1]; }
int u6 (int f) { int a = 0; char *c = (char *) &a; c[0] = f; return a; }
int *gp;
int g2 (int *);
int u7 (int f) { int a = f; gp = &a; return a; }
int u8 (int f) { int a = f; int *p = &a; g2 (p); return a; }
int u9 (int f) { int a = f; char *c = (char *) &a; return c[0]; }
