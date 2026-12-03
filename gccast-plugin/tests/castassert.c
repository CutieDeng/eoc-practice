/* GCC 12's DOM folds with evrp_range_analyzer's legacy ranges: the
   asserts register_edge_assert_for derives from a condition (range tests
   through a cast and a PLUS, EQ / NE through uses and definitions, a
   signed test of an unsigned value, conversions, the splits of & and |
   of comparisons, the overflow test) and the statements' ranges computed
   from their operands' legacy ranges (w1, w2: the ranger's recomputation
   on the edge is not GCC 12's).  GCC 15 decides a8 through GORI's
   relation refinement (ovfrel.c).  */
void g1 (void); void g2 (void); void h (int);
void w1 (int x) { unsigned char c = x; h (c); if (x >= 0 && x < 10) { h (1); if (c > 20) g1 (); } }
void w2 (unsigned x) { unsigned m = x & 255; unsigned char c = x; h (m); h (c); if (x < 10) { h (1); if (m > 20 || c > 20) g1 (); } }
void w4 (unsigned x, int k) { unsigned short s = x; h (s); if (k) h (2); if (x < 100) { h (3); if (s >= 200) g1 (); } }
void w6 (unsigned x, int k) { unsigned m = x & 0xffff; h (m); if (k) h (1); if (x < 300) { h (2); if (m > 400) g1 (); } }
void z3 (int i) { long l = i; signed char c = i; h (l); h (c); if (l >= 0 && l < 10) { h (1); if (c > 20) g1 (); } }
/* the range test (unsigned) x - 4 <= 5 gives x in [4, 9] */
void a1 (int x) { if (x >= 4 && x <= 9) { h (1); if (x > 12) g1 (); } }
/* x == 7 makes y = x + 3 equal 10 (a use of x) */
void a2 (int x) { int y = x + 3; h (y); if (x == 7) { h (1); if (y != 10) g1 (); } }
/* y = x - 2 == 5 gives x == 7 (the definition) */
void a3 (int x) { int y = x - 2; h (y); if (y == 5) { h (1); if (x != 7) g1 (); } }
/* (int) u < 0 for unsigned u: u >= 2^31 */
void a4 (unsigned u) { int i = (int) u; h (i); if (i < 0) { h (1); if (u < 100) g1 (); } }
/* a test through a widening conversion */
void a5 (unsigned char c) { int i = c; h (i); if (i < 10) { h (1); if (c > 30) g1 (); } }
/* a && b split: both comparisons hold */
void a6 (int x, int y) { _Bool p = x > 5; _Bool q = y < 3; h (p); if (p & q) { h (1); if (x < 2 || y > 7) g1 (); } }
/* !(a || b): both false */
void a7 (int x, int y) { _Bool p = x > 5; _Bool q = y < 3; h (q); if (!(p | q)) { h (1); if (x > 10) g1 (); } }
/* the overflow test b = a + 1, b < a */
void a8 (unsigned a, int k) { unsigned b = a + 1; h (b); if (b < a) { h (1); if (a != 0xffffffffu) g1 (); } }
