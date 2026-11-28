/* match.pd (bit_and (bit_not SSA_NAME@0) INTEGER_CST@1) -> @0 ^ @1 when
   get_nonzero_bits (@0) & ~@1 == 0, and X ^ ~0 -> ~X */
extern void set (int);
extern int get (void);

/* a null pointer known by CCP: _2 & ~dbg becomes ~dbg, not a copy of
   the earlier ~dbg */
int
main (int argc, char **argv)
{
  _Bool dbg = 0;
  char *old = 0;
  if (argc > 1)
    dbg = 1;
  if (get ())
    return 1;
  if (old == 0 && !dbg)
    set (1);
  return 0;
}

/* the nonzero bits of x exceed the mask: ~x & 1 stays */
int
f (int x)
{
  return ~x & 1;
}

/* x has nonzero bits 3 after CCP: ~x & 3 -> x ^ 3 */
int
g (int y)
{
  int x = y & 3;
  set (x);
  return ~x & 3;
}

/* x ^ -1 -> ~x */
int
h (int x)
{
  int m = -1;
  return x ^ m;
}

/* a comparison xor 1 is inverted before X ^ ~0 applies */
int
k (int a, int b)
{
  _Bool c = a < b;
  _Bool one = 1;
  return c ^ one;
}

/* BIT_FIELD_REF of a constant folds (fold_ternary native encode /
   interpret) once forwprop propagates the register's value */
int
e (void)
{
  unsigned short t = 0xBE00;
  if (((unsigned char *) &t)[0] == 0xBE)
    return 1;
  if (((unsigned char *) &t)[1] == 0xBE)
    return 2;
  return 0;
}
