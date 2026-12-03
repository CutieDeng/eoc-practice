void g1 (void); void g2 (void); void h (int);
/* (x & 0xf0) == 0x30: x in [0x30, 0x3f] + higher bits */
void m1 (unsigned x) { unsigned t = x & 0xf0; h (t); if (t == 0x30) { h (1); if (x < 0x30) g1 (); } }
/* (x >> 4) == 3: x in [0x30, 0x3f] */
void m2 (unsigned x) { unsigned t = x >> 4; h (t); if (t == 3) { h (1); if (x > 0x3f) g1 (); } }
/* (unsigned char) x > 200: x >= 201 */
void m3 (unsigned x) { unsigned char c = x; h (c); if (c > 200) { h (1); if (x < 200) g1 (); } }
/* (x & 7) != 0: x != 0 */
void m4 (unsigned x) { unsigned t = x & 7; h (t); if (t != 0) { h (1); if (x == 0) g1 (); } }
/* (x & 0xff00) != 0: x >= 256 */
void m5 (unsigned x) { unsigned t = x & 0xff00; h (t); if (t != 0) { h (1); if (x < 256) g1 (); } }
/* (x >> 3) < 5: x < 40 */
void m6 (unsigned x) { unsigned t = x >> 3; h (t); if (t < 5) { h (1); if (x >= 40) g1 (); } }
/* (x & ~15) == 32: is_masked_range_test, x in [32, 47] */
void m7 (unsigned x) { unsigned t = x & ~15u; h (t); if (t == 32) { h (1); if (x > 47) g1 (); } }
/* (x & 0xf) <= 3 */
void m8 (unsigned x) { unsigned t = x & 0xf; h (t); if (t <= 3) { h (1); if (t > 5) g1 (); } }
/* (x >> 4) <= 2: x <= 0x2f */
void m9 (unsigned x) { unsigned t = x >> 4; h (t); if (t <= 2) { h (1); if (x > 0x2f) g1 (); } }
/* signed (x >> 2) > 5: x >= 24 */
void m10 (int x) { int t = x >> 2; h (t); if (t > 5) { h (1); if (x < 24) g1 (); } }
/* (x & 0xf0) >= 0x40: x >= 0x40 */
void m11 (unsigned x) { unsigned t = x & 0xf0; h (t); if (t >= 0x40) { h (1); if (x < 0x40) g1 (); } }
/* the operand of a same-precision cast */
void m12 (int x) { unsigned y = x; h (y); unsigned t = y & 0xf0; h (t); if (t == 0x30) { h (1); if (x == 5) g1 (); } }
/* (unsigned short) x < 100 */
void m13 (unsigned x) { unsigned short s = x; h (s); if (s < 100) { h (1); if (x == 200) g1 (); } }
/* (x & ~15) != 0: x >= 16 */
void m14 (unsigned x) { unsigned t = x & ~15u; h (t); if (t != 0) { h (1); if (x < 16) g1 (); } }
/* signed (x & 0xf0) < 0x40 */
void m15 (int x) { int t = x & 0xf0; h (t); if (t < 0x40) { h (1); if (x == 0x50) g1 (); } }
/* (x >> 4) != 3 */
void m16 (unsigned x) { unsigned t = x >> 4; h (t); if (t != 3) { h (1); if (x == 0x35) g1 (); } }
