void g1 (void); void h (int); void hu (unsigned);
/* x * x + 1 <= 0: X + C1 CMP C2 then the nonnegative X < 0 */
void f1 (int x) { int t = x * x + 1; h (t); if (t <= 0) g1 (); }
/* x + 5 > 3 with x known nonnegative after the rewrite: x > -2 */
void f2 (int x) { int t = x + 5; h (t); if (t == 3) g1 (); }
/* (x & 0xf0) == 0x0f: never */
void f3 (int x) { int t = x & 0xf0; h (t); if (t == 0x0f) g1 (); }
/* (x | 1) == 0: never */
void f4 (int x) { int t = x | 1; h (t); if (t == 0) g1 (); }
/* (unsigned char) x > 300: never (widening in the comparison) */
void f5 (unsigned char c) { int t = c; h (t); if (t > 300) g1 (); }
/* -x == 5 */
void f6 (int x) { int t = -x; h (t); if (t == 5) g1 (); }
/* ~x == 5 */
void f7 (int x) { int t = ~x; h (t); if (t == 5) g1 (); }
/* x - y == 0 with multiple uses */
void f8 (int x, int y) { int t = x - y; h (t); if (t == 0) g1 (); }
/* (x >> 31) > 1: never for int */
void f9 (int x) { int t = x >> 31; h (t); if (t > 1) g1 (); }
/* x * 4 == 3: never */
void f10 (int x) { int t = x * 4; h (t); if (t == 3) g1 (); }
/* x % 4 > 3 (signed) */
void f11 (int x) { int t = x % 4; h (t); if (t > 3) g1 (); }
/* unsigned x / 16 > 0x10000000: never */
void f12 (unsigned x) { unsigned t = x / 16; hu (t); if (t > 0x10000000u) g1 (); }
/* (short) x == 70000: never */
void f13 (int x) { short s = x; h (s); if (s == 70000) g1 (); }
/* x + 1 < x style with a name: t = x + 1; t > x */
void f14 (int x) { int t = x + 1; h (t); if (t > x) h (3); else g1 (); }
/* (x ^ 5) == 5 */
void f15 (int x) { int t = x ^ 5; h (t); if (t == 5) g1 (); }
/* max (x, 10) < 5 */
void f16 (int x) { int t = x < 10 ? 10 : x; h (t); if (t < 5) g1 (); }
/* abs (x) == -1 */
void f17 (int x) { int t = __builtin_abs (x); h (t); if (t == -1) g1 (); }
/* single-use definitions: the combined condition replaces the test */
void k1 (int x) { int t = x + 5; if (t > 10) h (1); }
void k2 (int a, int b) { int t = a - b; if (t != 0) h (2); }
void k3 (int x) { int t = x * 2; if (t == 6) h (3); }
void k4 (int x) { int t = ~x; if (t < 5) h (4); }
void k5 (int x) { int t = -x; if (t > 3) h (5); }
void k6 (int x) { long t = x; if (t > 5) h (6); }
void k7 (unsigned x) { unsigned t = x >> 2; if (t == 0) h (7); }
void k8 (int x, int y) { int t = x ^ y; if (t == 0) h (8); }
void k9 (unsigned char c) { int t = c; if (t < 300) h (9); }
void k10 (int x) { int t = x & 8; if (t != 0) h (10); }
void k11 (unsigned x) { unsigned t = x + 4294967295u; if (t < 9) h (11); }
void k12 (int x) { int t = x - 7; if (t >= 0) h (12); }
void k13 (short s) { int t = s; if (t == 70000) h (13); }
void k14 (int x) { _Bool b = x > 3; int t = b; if (t != 0) h (14); }
void k15 (int x, int y) { int t = x + y; if (t == x) h (15); }
void k16 (unsigned x) { unsigned t = x * 4; if (t == 8) h (16); }
