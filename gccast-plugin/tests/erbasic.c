void g1 (void); void h (int); void hp (void *);
struct S { int a; int f; };
void e1 (int x) { int t = x * x; h (t); if (t < 0) g1 (); }
void e1b (int x) { int t = x * x; h (t); if (t > 5) { h (1); if (t < 0) g1 (); } }
/* REALPART of the same */
/* &s->f is nonnull */
void e4 (struct S *s) { int *p = &s->f; hp (p); if (p == 0) g1 (); }
/* popcount of a small value */
void e6 (unsigned x) { if (x < 16) { int t = __builtin_popcount (x); h (t); if (t > 4) g1 (); } }
/* a bool load widened */
void e8 (_Bool *p) { int t = *p; h (t); if (t > 1) g1 (); }
/* x / y with x nonnegative */
void e13 (int x, int y) { if (x >= 0 && y > 0) { int t = x / y; h (t); if (t < 0) g1 (); } }
/* abs */
void e14 (int x) { int t = __builtin_abs (x); h (t); if (t < 0) g1 (); }
/* x * x in a later block */
void e15 (int x, int c) { int t = x * x; h (t); if (c) h (2); if (t < 0) g1 (); }
/* nonnegative through a PLUS of nonnegatives, in a later block */
void e16 (int x, int y, int c) { int t = x * x; int u = t + 4; h (u); if (c) h (2); if (u < 0) g1 (); }
/* a varying MULT: x * y is not nonnegative */
void e17 (int x, int y) { int t = x * y; h (t); if (t < 0) g1 (); }
/* nonnegative compared with a name */
void e18 (int x, int y) { int t = x * x; h (t); if (y < 0) { h (1); if (t < y) g1 (); } }
/* unsigned division by a nonzero value and a nonnegative signed one */
void e19 (int x) { int t = (x & 0xff) * (x & 0xff); h (t); if (t > 65025) g1 (); }
/* x * x then == -1 */
void e20 (int x) { int t = x * x; h (t); if (t == -1) g1 (); }
/* abs >= 0 is true */
void e21 (int x) { int t = __builtin_abs (x); h (t); if (t >= 0) h (3); else g1 (); }
/* the nonnegative range in a later block, compared with a negative name */
void e22 (int x, int y, int c) { int t = x * x; h (t); if (c) h (2); if (y < -3) { h (1); if (t <= y) g1 (); } }
/* (x & 0x7fff) * (y & 0x7fff) is nonnegative */
void e23 (int x, int y) { int t = (x & 0x7fff) * (y & 0x7fff); h (t); if (y < 0) { h (1); if (t < y) g1 (); } }
