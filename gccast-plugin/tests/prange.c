/* GCC 15 export_global_ranges of pointers: "[prange] T [1, +INF]" when
   set_range_info marks a name non-null (SSA_NAME_PTR_INFO pt.null).  */
void g (unsigned *);
unsigned e1 (unsigned *a) { g (a + 4); return a[0]; }
unsigned *e2 (unsigned *a, int f) { unsigned *p = a + 4; if (f) p = a + 8; g (p); return p; }
unsigned e3 (unsigned *a, unsigned *b, int n) { unsigned s = 0, u = 1; for (int i = 0; i < n; i++) { s = s + u + a[i] + b[i] + a[i + 1] + b[i + 1]; u = u * 3; } return s; }
unsigned *e4 (unsigned *a, int n) { unsigned *p = a + 2; for (int i = 0; i < n; i++) g (p); return p; }
void e9 (unsigned *a, int f, int n) { for (int i = 0; i < n; i++) { unsigned *p = f ? a + 4 : a + 8; if (p == 0) g (a); g (p); } }
void e12 (unsigned **b) { for (int i = 0; i < 2; i++) { unsigned *p = b[i] + 4; if (p == 0) g (b[0]); g (p); } }
void e13 (unsigned **b, int f) { for (int i = 0; i < 2; i++) { unsigned *p = f ? b[i] + 4 : b[i] + 8; if (p == 0) g (b[0]); g (p); } }
