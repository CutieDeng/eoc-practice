/* GCC 15's GORI solves a comparison's operands with the relation the
   comparison implies (refine_using_relation): with B = A +- CST, B < A or
   B > A selects the wrapping or the normal part of A's range
   (adjust_op1_for_overflow, unsigned only).  GCC 12 decides these through
   vr_values' overflow test and range tests.  */
void g1 (void); void g2 (void); void h (int);
/* b = a + 1, b < a: a is UINT_MAX */
void o1 (unsigned a) { unsigned b = a + 1; h (b); if (b < a) { h (1); if (a != 0xffffffffu) g1 (); } }
/* b = a + 3, b < a: a in [UINT_MAX - 2, UINT_MAX] */
void o2 (unsigned a) { unsigned b = a + 3; h (b); if (b < a) { h (1); if (a < 0xfffffff0u) g1 (); } }
/* b = a - 1, b > a: a is 0 */
void o3 (unsigned a) { unsigned b = a - 1; h (b); if (b > a) { h (1); if (a != 0) g1 (); } }
/* b = a + 1, b > a: no wrap, a < UINT_MAX */
void o4 (unsigned a) { unsigned b = a + 1; h (b); if (b > a) { h (1); if (a == 0xffffffffu) g1 (); } }
/* signed: no adjustment */
void o5 (int a) { int b = a + 1; h (b); if (b < a) { h (1); if (a != 0x7fffffff) g1 (); } }
/* the operand is the second one: b = 5 + a */
void o6 (unsigned a) { unsigned b = 5 + a; h (b); if (a > b) { h (1); if (a < 0xfffffffau) g1 (); } }
/* b's range after the test: b <= 2 */
void o7 (unsigned a) { unsigned b = a + 3; h (b); if (b < a) { h (1); if (b > 2) g1 (); } }
