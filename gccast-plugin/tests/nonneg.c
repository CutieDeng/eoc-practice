/* tree_expr_nonnegative_p: GCC 15 turns a non-negative signed division by a
   power of two into a shift (bit_and, multiplication with undefined
   overflow, a PHI); the other cases fold on both versions */
int g1 (int x) { int y = x & 0x7fff; return y / 4; }
int g2 (int x) { int y = x & 0xff; return y % 8; }
int g3 (unsigned char c) { int y = c; return __builtin_abs (y); }
int g4 (int x) { int y = x & 0xffff; return y < 0; }
int g5 (int a, int b) { int y = (a & 0xff) * (b & 0xff); return y / 2; }
int g6 (int x) { int y = __builtin_popcount (x); return y % 4; }
int g7 (int c, int a) { int y = c ? (a & 7) : 5; return y / 2; }
int g8 (int x) { int y = x >> 1; return y / 4; }
