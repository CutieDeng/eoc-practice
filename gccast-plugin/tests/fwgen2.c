void g1 (void); void h (int); void hu (unsigned);
/* the defining multiplication is not looked through: a * 3 + 1 == 5 stays */
void m1 (int y) { int a = y * 3; h (a); int t = a + 1; h (t); if (t == 5) g1 (); }
void m2 (int y) { int a = y * 5; h (a); int t = a - 2; h (t); if (t == 1) g1 (); }
/* a negation behind a plus */
void m3 (int y) { int a = -y; h (a); int t = a + 3; h (t); if (t == 3) g1 (); }
/* a conversion behind a plus */
void m4 (unsigned char c) { int a = c; h (a); int t = a + 1; h (t); if (t > 300) g1 (); }
/* a multiplication by zero hidden behind a copy chain */
void m5 (int y, int z) { int a = y * z; h (a); int t = a * 4; h (t); if (t == 2) g1 (); }
/* x * 6 == 9 directly (multi-use) */
void m6 (int y) { int t = y * 6; h (t); if (t == 9) g1 (); }
/* abs behind a plus */
void m7 (int y) { int a = __builtin_abs (y); h (a); int t = a + 1; h (t); if (t == 0) g1 (); }
/* max behind a minus */
void m8 (int y) { int a = y > 10 ? y : 10; h (a); int t = a - 10; h (t); if (t < 0) g1 (); }
