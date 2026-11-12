int g (int);
int k1 (int x, int f) { int c = 5; if (f) c = 5; int t = x + 3; if (t == c) return g (1); return 0; }
int k2 (int x, int f) { int c = 5; if (f) c = 5; int t = -x; if (t == c) return g (2); return 0; }
int k3 (int x, int y, int f) { int c = 0; if (f) c = 0; int t = x ^ y; if (t == c) return g (3); return 0; }
int k4 (int x, int y, int f) { int c = 0; if (f) c = 0; int t = x - y; if (t != c) return g (4); return 0; }
int k5 (int x, int f) { int c = 0; if (f) c = 0; int t = x * 4; if (t == c) return g (5); return 0; }
int k6 (unsigned x, int f) { unsigned c = 7; if (f) c = 7; unsigned t = x + 3; if (t < c) return g (6); return 0; }
int k7 (int x, int f) { int c = 5; if (f) c = 5; int t = x + 3; g (t); if (t == c) return g (7); return 0; }
int k8 (int x, int y, int f) { int c = 0; if (f) c = 0; int t = x ^ y; g (t); if (t == c) return g (8); return 0; }
int k9 (int x, int f) { int c = 5; if (f) c = 5; int t = -x; g (t); if (t == c) return g (9); return 0; }
int k10 (unsigned x, int f) { unsigned c = 5; if (f) c = 5; unsigned t = -x; if (t == c) return g (10); return 0; }
int k11 (int x, int f) { int c = -2147483647 - 1; if (f) c = -2147483647 - 1; int t = x + 1; if (t < c) return g (11); return 0; }
int k12 (int x, int f) { int c = -2147483647 - 1; if (f) c = -2147483647 - 1; int t = x + 1; if (t == c) return g (12); return 0; }
int k13 (int x, int y) { int t = x - y; g (t); if (t == 0) return g (13); return 0; }
int k14 (int x, int y) { int t = x ^ y; g (t); if (t == 0) return g (14); return 0; }
int k15 (int x, int y) { int t = x - y; if (t != 0) return g (15); return 0; }
