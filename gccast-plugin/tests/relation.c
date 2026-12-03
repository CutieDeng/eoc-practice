/* The relation oracle (value-relation.cc dom_oracle, GCC 15's ranger):
   relations from conditions on single-predecessor edges, from statements
   (lhs_op1_relation of PLUS / MINUS / RSHIFT / copies), equivalence sets
   and transitive relations, queried when dom2 folds.  GCC 12's DOM
   decides most of them with evrp's symbolic legacy ranges (symvr.c).  */
void g1 (void); void g2 (void); void h (int);
/* a float equivalence: x * y is a square */
void r2 (double x, double y) { if (x == y) { double z = x * y; if (z < 0.0) g1 (); } }
/* unsigned minus with a >= b: d <= a */
void r3 (unsigned a, unsigned b) { if (a >= b) { unsigned d = a - b; h (d); if (d > a) g1 (); } }
/* cache refinement through an equivalence */
void r4 (int a, int b) { if (a == b) { h (0); if (b > 10) { h (1); if (a < 5) g1 (); } } }
/* float: on the true edge of x < y neither is a NaN, x <= y is true */
void r5 (double x, double y) { if (x < y) { h (0); if (x <= y) g1 (); else g2 (); } }
/* float: the false edge of x >= y gives x < y with a possible NaN, so
   x < y is not decided (frelop_early_resolve) */
void r16 (double x, double y) { if (!(x >= y)) { h (0); if (x < y) g1 (); else g2 (); } }
/* float: x < y does not make x >= y false for FRE (invert_tree_comparison
   honors NaNs) nor for DOM (invert_truthvalue gives no comparison); the
   ranger folds it on the true edge */
void r17 (double x, double y) { if (x < y) { h (0); if (x >= y) g1 (); } }
/* a boolean GORI export: c = a < b, if (c) */
void r6 (int a, int b, int k) { _Bool c = a < b; h (k); if (c) { h (0); if (a >= b) g1 (); } }
/* plus with a negative constant: b < a */
void r7 (int a) { int b = a - 3; h (b); if (b >= a) g1 (); h (b); }
/* relation_fold_and_or */
void r8 (int a, int b, int k) { _Bool c1 = a < b; h (k); _Bool c2 = a > b; h (c1); h (c2); if (c1 & c2) g1 (); }
/* rshift by a variable count */
void r9 (unsigned a, int k) { unsigned b = a >> k; h (b); if (k >= 0 && b > a) g1 (); }
/* the relation of the condition: b - a > 0 */
void r1 (int a, int b) { if (a < b) { int d = b - a; h (d); if (d <= 0) g1 (); } }
/* transitive: a < b, b < c => a < c */
void r10 (int a, int b, int c) { if (a < b) { h (0); if (b < c) { h (1); if (a < c) g1 (); else g2 (); } } }
/* b = a + 1 (no wrap for a < 100) => b > a */
void r11 (unsigned a) { if (a < 100) { unsigned b = a + 1; h (b); if (b <= a) g1 (); } }
/* equivalence sets: a == b, b == c => a == c */
void r12 (int a, int b, int c) { if (a == b) { h (0); if (b == c) { h (1); if (a != c) g1 (); } } }
/* le then lt: a <= b, b < c => a < c */
void r13 (int a, int b, int c) { if (a <= b) { h (0); if (b < c) { h (1); if (a >= c) g1 (); } } }
/* a != b: a - b is nonzero */
void r14 (int a, int b) { if (a != b) { int d = a - b; h (d); if (d == 0) g1 (); } }
/* transitive through an equivalence, not reached: the call stays */
void r15 (int a, int b, int c, int d) { if (a < b) { h (0); if (b == c) { h (1); if (c < d) { h (2); if (a >= d) g1 (); } } } }
