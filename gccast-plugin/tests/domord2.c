int g (int);
int d4 (int n, int m) { int s = 0; int *ps = &s; for (int i = 0; i < n; i++) { for (int j = 0; j < m; j++) *ps = *ps + j; for (int k = 0; k < m; k++) *ps = *ps + k; } return s; }
