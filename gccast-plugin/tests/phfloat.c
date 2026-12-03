/* phiopt with a floating point condition: cond ? 0 : 2^k and its
   relatives (the condition cannot be inverted with NaNs honoured: the
   boolean is negated with BIT_NOT_EXPR) */
int p1 (double x) { return x > 0.0 ? 0 : 2; }
int p2 (double x) { return x > 0.0 ? 2 : 0; }
int p3 (double x) { return x < 1.0 ? 0 : 1; }
int p4 (double x) { return x < 1.0 ? 1 : 0; }
int p5 (double x) { return x == 3.0 ? 0 : 8; }
int p6 (double x, double y) { return x >= y ? 0 : 4; }
int p7 (double x) { return x != x ? 0 : 1; }
int p8 (double x) { return x <= 2.0 ? -1 : 0; }
int p9 (double x) { int r = 0; if (x > 0.0) r = 16; return r; }
int p10 (double x) { int r = 3; if (x > 0.0) r = 0; return r; }
int p11 (double x) { int r = 1; if (x < 1.0) r = 0; return r; }
int p12 (int i) { int r = 4; if (i > 3) r = 0; return r; }
int p13 (int i) { int r = 0; if (i == 2) r = 8; return r; }
int p14 (int i) { int r = 0; if (i < 5) r = -1; return r; }
int p15 (double x) { int r = -1; if (x != 0.0) r = 0; return r; }
