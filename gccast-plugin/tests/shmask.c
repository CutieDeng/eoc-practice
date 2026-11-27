/* match.pd "Fold (X << C1) & C2 into (X << C1) & (C2 | ((1 << C1) - 1)),
   (X >> C1) & C2 into (X >> C1) & (C2 | ~((type) -1 >> C1))" (12.5 and
   15.2 alike).  hi: (int) (u16 >> 8) & 255 -- the conversion rule gives
   (int) ((u16 >> 8) & 255), the shift zeroes the high 8 bits, the mask
   widens to 65535 and the AND goes (forwprop1); lo: (x << 8) & 0xff00
   widens to 0xffff; gone: (x << 16) & 0xff00 is 0; top: a signed
   x >> 24 & 255 becomes an unsigned shift; nib: a zero-extended
   unsigned char shifted in its own type.  */
extern void use (int);

void hi (const unsigned short *p, int n)
{
  for (int i = 0; i < n; i++)
    use (p[i] >> 8 & 0xff);
}

/* each shift in its own statement, so GENERIC folding does not see the
   AND: the rule applies on GIMPLE (forwprop1) */
unsigned lo (unsigned x) { unsigned t = x << 8; return t & 0xff00; }

unsigned gone (unsigned x) { unsigned t = x << 16; return t & 0xff00; }

int top (int x) { int t = x >> 24; return t & 0xff; }

int nib (unsigned char c) { int w = c; int t = w >> 4; return t & 0xf; }
