int g (int);
int s1 (int n) { int s = 0; int *ps = &s; for (int i = 0; i < n; i++) *ps = *ps + i; return s; }
int s4 (int n, int m) { int s = 0; int *ps = &s; for (int i = 0; i < n; i++) for (int j = i + 1; j < m; j++) *ps = *ps + j; return s; }
int s6 (int n) { int s = 0; int *ps = &s; for (int i = 0; i < n; i++) { *ps = *ps + i; g (i); } return s; }
