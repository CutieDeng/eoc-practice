int g (int);
int d1 (int n, int m) { int s = 0; int *ps = &s; for (int i = 0; i < n; i++) for (int j = 0; j < m; j++) *ps = *ps + j; return s; }
int d2 (int n, int f) { int s = 0; int *ps = &s; int c = 0; if (f) c = 0; if (c) g (1); for (int i = 0; i < n; i++) *ps = *ps + i; return s; }
int d3 (int n, int m) { int s = 0; int *ps = &s; for (int i = 0; i < n; i++) *ps = *ps + i; for (int j = 0; j < m; j++) *ps = *ps + j; return s; }
