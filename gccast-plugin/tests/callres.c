/* match.pd rules on built-in calls: a call result (popcount & 1 ->
   parity), a call simplified (parity (~x) -> parity (x)), calls matched
   as operands */
int f1 (unsigned x) { return __builtin_popcount (x) & 1; }
int f3 (unsigned x) { return __builtin_popcount (x) == 0; }
int f4 (unsigned x) { return __builtin_ctz (x | 1); }
unsigned f5 (unsigned x) { return __builtin_bswap32 (__builtin_bswap32 (x)); }
int f6 (unsigned x) { return __builtin_parity (~x); }
int f7 (unsigned short s) { return __builtin_clz ((unsigned) s); }
int f8 (int x) { return __builtin_ffs (x) == 0; }
int f9 (unsigned long x) { return __builtin_popcountl (x & 0xff); }
/* the call is built in GIMPLE: popcount and & 1 are separate statements */
int f12 (unsigned x) { int t = __builtin_popcount (x); return t & 1; }
int f13 (unsigned x) { int t = __builtin_parity (x); unsigned y = ~x; return t + __builtin_parity (y); }
/* the ranges of built-in calls fold the conditions */
int f14 (unsigned x) { int c = __builtin_popcount (x & 0xf); if (c > 4) return 7; return c; }
int f15 (unsigned short s) { int c = __builtin_clz ((unsigned) s); if (c < 16) return 9; return c; }
/* GCC 15: popcount of a zero-extended char is the internal .POPCOUNT
   (popcount<mode>2 covers QImode); ffs of a non-zero value is ctz + 1 */
int f2 (unsigned char c) { return __builtin_popcount (c); }
int f16 (unsigned x) { int c = __builtin_ffs (x | 1); if (c == 0) return 5; return c; }
