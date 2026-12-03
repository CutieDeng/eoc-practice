/* Partial equivalences (value-relation.cc, GCC 15): a cast or a mask by
   2^n - 1 registers lhs_op1_relation VREL_PE8 ... PE64 with its operand
   (operator_cast: not for a sign extension of a possibly negative value;
   operator_bitwise_and); the members of one set share their low bits, and
   the ranger's fill_block_cache refines a name with the range of a member
   whose partial equivalence covers the name's precision (cast to its
   type).  GCC 12 has none of this.  */
void g1 (void); void h (long);
/* two widths of one name: s < 10 refines c */
void y1 (unsigned x) { unsigned char c = x; unsigned short s = x; h (c); h (s); if (s < 10) { h (1); if (c > 20) g1 (); } }
/* a mask and a cast: m < 10 refines c */
void y2 (unsigned x) { unsigned char c = x; unsigned m = x & 0xff; h (c); h (m); if (m < 10) { h (1); if (c > 20) g1 (); } }
/* through a join */
void y3 (unsigned x, int k) { unsigned char c = x; unsigned short s = x; h (c); h (s); if (s < 10) { if (k) h (1); else h (2); if (c > 20) g1 (); } }
/* a 16-bit mask with an 8-bit cast */
void z1 (unsigned x) { unsigned char c = x; unsigned m = x & 0xffff; h (c); h (m); if (m < 10) { h (1); if (c > 20) g1 (); } }
/* a 64-bit name, 32-bit and 8-bit casts */
void z2 (unsigned long x) { unsigned char c = x; unsigned u = x; h (c); h (u); if (u < 10) { h (1); if (c > 20) g1 (); } }
/* the wide name is refined by the narrow one: not used (prec > bits) */
void z4 (unsigned x) { unsigned char c = x; h (c); if (c < 10) { h (1); if (x > 300) g1 (); } }
/* a mask not of the form 2^n - 1 */
void z5 (unsigned x) { unsigned char c = x; unsigned m = x & 0x7f; h (c); h (m); if (m < 10) { h (1); if (c > 200) g1 (); } }
#if __GNUC__ >= 13
/* sign extension of a possibly negative int: no partial equivalence */
void z3 (int i) { long l = i; signed char c = i; h (l); h (c); if (l >= 0 && l < 10) { h (1); if (c > 20) g1 (); } }
#endif
