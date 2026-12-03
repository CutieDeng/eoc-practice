void g1 (void); void h (int);
/* IMAGPART of an add overflow that cannot overflow */
void e2 (unsigned char a, unsigned char b) { int r; int o = __builtin_add_overflow (a, b, &r); h (o); if (o) g1 (); h (r); }
/* REALPART of the same */
void e3 (unsigned char a, unsigned char b) { int r; __builtin_add_overflow (a, b, &r); h (r); if (r > 510) g1 (); }
/* sub overflow flag with small ranges */
void e11 (int a, int b) { if (a > 0 && a < 100 && b > 0 && b < 100) { int r; int o = __builtin_sub_overflow (a, b, &r); h (o); if (o) g1 (); h (r); } }
/* mul overflow realpart */
void e12 (unsigned char a, unsigned char b) { int r; __builtin_mul_overflow (a, b, &r); h (r); if (r < 0) g1 (); }
/* the flag may be set: kept */
void e13 (unsigned a, unsigned b) { unsigned r; int o = __builtin_sub_overflow (a, b, &r); h (o); if (o) g1 (); h (r); }
/* always overflows into an unsigned char */
void e14 (unsigned char a, unsigned char b) { if (a > 200 && b > 200) { unsigned char r; int o = __builtin_add_overflow (a, b, &r); h (o); if (!o) g1 (); h (r); } }
/* a constant operand */
void e15 (int a) { int r; if (a > 0 && a < 1000) { int o = __builtin_add_overflow (a, 5, &r); h (o); if (o) g1 (); h (r); if (r > 1004) g1 (); } }
/* signed multiplication of small values */
void e16 (signed char a, signed char b) { int r; int o = __builtin_mul_overflow (a, b, &r); h (o); if (o) g1 (); if (r > 16384) g1 (); }
/* the result wraps: unsigned r of x + 1 with x near the maximum */
void e17 (unsigned x) { if (x > 4294967290u) { unsigned r; __builtin_add_overflow (x, 1u, &r); h (r); if (r > 5 && r < 4294967291u) g1 (); } }
/* only the flag is used */
void e18 (int a, int b) { int r; if (__builtin_mul_overflow (a, b, &r)) g1 (); }
