/* match.pd fold_plusminus_mult: (A * C) +- (B * C) -> (A +- B) * C,
   A +- A * C -> A * (1 +- C), A * C +- A -> A * (C +- 1), and (GCC 15)
   (A * B) + (-C) -> (B - C/A) * A.  One operation per statement so the
   front end's fold_plusminus_mult_expr does not see them.  */
int f1 (int c) { int x1 = c * 7; int x2 = (c + 2) * 7; int x3 = (c + 5) * 7; return x1 + x2 + x3; }
int f2 (int x, int y, int z) { int a = x * y; int b = x * z; return a + b; }
unsigned f3 (unsigned x, unsigned y, unsigned z) { unsigned a = x * y; unsigned b = x * z; return a + b; }
int f4 (int x) { int a = x * 3; return a + x; }
int f5 (int x) { int a = x * 3; return x - a; }
int f6 (int x) { int a = x * 3; return a - x; }
int f7 (int c) { int a = c * 5; return a + 5; }
int f8 (int c) { int a = c * 5; return a - 10; }
unsigned f9 (unsigned x, unsigned *p) { unsigned a = x * 3; unsigned b = x * 5; *p = a; return a + b; }
unsigned f10 (unsigned x, unsigned *p, unsigned *q) { unsigned a = x * 3; unsigned b = x * -2u; *p = a; *q = b; return a + b; }
int f11 (int c, int y, int z) { int t = (c & 254) | 1; int a = t * y; int b = t * z; return a + b; }
unsigned f12 (unsigned c) { unsigned a = c * 6; return a - 12; }
unsigned f13 (unsigned x, unsigned y) { unsigned a = x * y; return x + a; }
unsigned f14 (unsigned x, unsigned y) { unsigned a = x * y; return a - x; }
int f15 (int c) { int a = c * -4; return a - 8; }
int f16 (int x, int y) { int a = x * 7; int b = y * 7; return a - b; }
