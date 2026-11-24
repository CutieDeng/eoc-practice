/* Shift counts in c_gimplify_expr: a count whose type is not compatible
   with unsigned int or int goes to unsigned int through the C front end's
   convert (convert_to_integer), which narrows through arithmetic:
   (unsigned long) x % 32 (folded to & 31) becomes (unsigned int) x & 31,
   a long sum is added in unsigned int, a negation is done unsigned, a
   widened char loses its widening, a constant count is converted.  */
unsigned long fdbit (int fd)
{
  return 1UL << ((unsigned long) fd % 32);
}

int lsum (int v, long a, long b)
{
  return v << (a + b);
}

unsigned rneg (unsigned v, long n)
{
  return v >> -n;
}

int cshift (int v, unsigned char c)
{
  return v << (unsigned long) c;
}

long kshift (long v)
{
  return v >> 3L;
}

int mixed (int v, unsigned long m, int k)
{
  return v << ((m ^ (unsigned long) k) & 7);
}
