/* GCC 12's DOM threads a block's outgoing edges with
   vrp_evaluate_conditional on evrp's symbolic legacy ranges at that
   block (its dominator chain), the path's statements evaluated with
   those ranges.  GCC 15 threads the same paths through the path relation
   oracle (PHI equivalences, statement and edge relations along the path,
   the ranger's dom_oracle as its root).  */
void g1 (void); void g2 (void); void h (int);
/* a < b dominates; the join's b <= a */
void t2 (int a, int b, int k) { if (a < b) { h (0); if (k) h (1); if (b <= a) g1 (); h (k); } }
/* an equality from the dominator, then a != b after a join */
void t3 (int a, int b, int k) { if (a == b) { if (k) h (1); else h (2); if (a != b) g1 (); h (3); } }
/* a PHI of names under a < b */
void t4 (int a, int b, int k) { int x = k ? a : b; h (0); if (a < b) { if (x <= b) g1 (); } h (x); }
/* the unsigned overflow test after a join */
void t5 (unsigned a, int k) { unsigned b = a + 1; h (b); if (k) h (1); if (a < 50 && b <= a) g1 (); }
/* d = b - a under a < b, tested after a join */
void t6 (int a, int b, int k) { if (a < b) { int d = b - a; h (d); if (k) h (1); if (d > 0) g1 (); else g2 (); } }
/* equivalences on both sides */
void t7 (int a, int b, int c, int k) { if (a == c) { h (0); if (b == c) { if (k) h (1); if (a != b) g1 (); } } }
/* a constant from the dominator, a name from the threaded block */
void u2 (int a, int b) { if (b < 10) { h (0); int x = 0; if (a < b) { h (1); x = 1; } if (a < 20) g1 (); h (x); } }
/* b < c dominates; from the block of a < b, a < c is true */
void t1 (int a, int b, int c) { if (b < c) { h (0); int x = 0; if (a < b) { h (1); x = 1; } if (a < c) g1 (); h (x); } }
/* the same, a >= c false */
void u1 (int a, int b, int c) { if (b < c) { h (0); int x = 0; if (a < b) { h (1); x = 1; } if (a >= c) g1 (); h (x); } }
/* equality on the threaded block's edge: a ~[c, c] on the other side (dom3) */
void u3 (int a, int b, int c) { if (b == c) { h (0); int x = 0; if (a == b) { h (1); x = 1; } if (a != c) g1 (); h (x); } }
/* unsigned: the symbolic bounds do not compare */
void u4 (unsigned a, unsigned b, unsigned c) { if (b < c) { h (0); unsigned x = 0; if (a < b) { h (1); x = 1; } if (a < c) g1 (); h (x); } }
/* the path's d = b - a with the threaded block's a < b */
void u5 (int a, int b) { int x = 0; if (a < b) { h (1); x = 1; } int d = b - a; if (d > 0) g1 (); h (x); }
/* a PHI argument equal to the result along the path: x == a, a < b */
void v1 (int a, int b, int c, int k) { if (a < b) { int x; if (k) { h (1); x = a; } else { h (2); x = c; } if (x < b) g1 (); h (x); } }
/* a boolean export: c = a < b decides the path's a >= b */
void v2 (int a, int b, int k) { _Bool c = a < b; h (k); int x = 0; if (c) { h (1); x = 1; } if (a >= b) g1 (); h (x); }
/* a relation registered by a statement on the path: d = a + 1 */
void v3 (int a, int k) { int x = 0; if (k) { h (1); x = 1; } int d = a + 1; h (d); if (d > a) g1 (); h (x); }
/* equality through two PHIs on the path */
void v4 (int a, int b, int k) { int x, y; if (k) { h (1); x = a; y = a; } else { h (2); x = a; y = b; } if (x == y) g1 (); h (x + y); }
