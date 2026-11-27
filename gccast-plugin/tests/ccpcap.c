/* ccp_finalize's set_bitmask (GCC 15) builds the exported range in an
   int_range<2>: VARYING with the known bits of PHI <200, -875574520>
   (MASK 0xcbcfcbc0 VALUE 0x8) is narrowed by set_range_from_bitmask to
   [-INF, -1][8, 8][64, +INF], and the intersect into two pairs extends
   the second to the last upper bound: [-INF, -1][8, +INF].  */
extern int pick (void);
extern void use (long long);
extern void note (int);

int code (void)
{
  int r;
  if (pick ())
    r = 200;
  else
    r = -875574520;
  use (r);
  note (r);
  return r != 200;
}
