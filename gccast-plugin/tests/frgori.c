/* GCC >= 13 GORI on float conditions (range-op-float op1_range /
   op2_range): ranges of names used under a float comparison, exported by
   DOM */
double g1 (double x) { if (x > 1.0) return x + 1.0; return 0.0; }
double g2 (double x) { if (x < 2.0) return x * 0.5; return 3.0; }
double g3 (double x) { if (x >= 0.0) return x - 1.0; return 1.0; }
double g4 (double x) { if (x <= -1.0) return -x; return 4.0; }
double g5 (double x, double y) { if (x < y) { if (y < 1.0) return x + 2.0; } return 0.0; }
double g6 (double x) { if (x == 3.0) return x + 1.0; return 2.0; }
double g7 (double x) { if (x != 3.0) return 1.0; return x * 2.0; }
double g8 (double x) { double y = x + 1.0; if (y > 2.0) return x * 3.0; return 0.0; }
double g9 (double x) { double y = __builtin_fabs (x); if (y < 4.0) return x + 10.0; return 0.0; }
double g10 (double x) { double y = x * 2.0; if (y <= 8.0) return x - 1.0; return 0.0; }
double g11 (double x) { double y = x / 4.0; if (y >= 1.0) return x + 0.5; return 0.0; }
double g12 (double x) { double y = 1.0 - x; if (y > 0.0) return x * 4.0; return 0.0; }
float g13 (float x) { if (x > 0.5f) return x + 1.0f; return 0.0f; }
double g14 (double x) { if (!(x < 1.0)) return x - 1.0; return 7.0; }
double g15 (double x, double y) { if (x > 1.0 && x < 3.0) return x * x; return y; }
