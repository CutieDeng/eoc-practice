/* GCC 12's DOM folds conditions with evrp_range_analyzer's legacy
   value ranges: symbolic bounds from NAME CMP NAME edges (a < b gives
   a in [-INF, b + -1]), equivalence sets, the overflow test of an
   unsigned B = A + CST, the symbolic MINUS of extract_range_from_binary_expr.
   GCC 15 decides the same through the ranger's relation oracle.  */
void g1 (void); void g2 (void); void h (int);
/* overflow test b = a + 1: b < a is a == UINT_MAX... here b <= a decided by the range */
void s1 (unsigned a) { if (a < 100) { unsigned b = a + 1; h (b); if (b <= a) g1 (); } }
/* b = a + 1, a > b only when b == 0 */
void s2 (unsigned a) { unsigned b = a + 1; h (b); if (a > 50) { if (a > b) g1 (); } }
/* b = a + 5: the vro / vri test against a's range */
void s3 (unsigned a) { if (a < 10) { unsigned b = a + 5; h (b); if (b < a) g1 (); } }
/* symbolic limit with a constant range: a < b, b in [0, 10] gives a in [MIN, 9] */
void s4 (int a, int b) { if (b >= 0 && b <= 10) { h (0); if (a < b) { h (1); if (a > 20) g1 (); } } }
/* equality chains through equivalences */
void s5 (int a, int b, int c) { if (a == b) { h (0); if (c == a) { h (1); if (b != c) g1 (); } } }
/* a <= b then b < a */
void s6 (int a, int b) { if (a <= b) { h (0); if (b < a) g1 (); } }
/* b > a then b - a >= 1 */
void s7 (int a, int b) { if (b > a) { int d = b - a; h (d); if (d < 1) g1 (); } }
/* pointers: only equality */
void s8 (int *p, int *q) { if (p == q) { h (0); if (p != q) g1 (); } }
/* unsigned symbolic compare needs undefined overflow: kept */
void s9 (unsigned a, unsigned b, unsigned c) { if (a < b) { h (0); if (b < c) { h (1); if (a < c) g1 (); else g2 (); } } }
/* a + 3 symbolic: a < b, d = b + 3 vs a */
void s10 (int a, int b) { if (a < b) { int d = b + 3; h (d); if (d <= a) g1 (); } }
