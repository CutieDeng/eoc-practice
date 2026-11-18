/* Loop exit tests proved with the conditions on entry to the loop
   (simplify_using_initial_conditions) and comparisons folded on GENERIC
   and GIMPLE (match.pd's magnitude, extreme-value and X +- C1 cmp C2
   rules).  copy_bounded: after header copying the copied test
   `0 < size - 1' folds to `size != 1' (GCC 12.5 ch2's region VN), and
   ivopts in 12.5 replaces the exit test `n < size - 1' by `n != size - 1'
   since the guard `size != 1' makes the loop's may_be_zero false.  */
void trap (void) __attribute__ ((noreturn));

unsigned long copy_bounded (char *dst, const char *src, unsigned long size)
{
  unsigned long n;
  char *p;
  const char *q;
  if (size == 0)
    trap ();
  for (p = dst, q = src, n = 0; *q != 0 && n < size - 1; n++, p++, q++)
    *p = *q;
  dst[n] = 0;
  while (*q++)
    n++;
  return n;
}

int above_min (unsigned x)
{
  return x > 0 ? 3 : 5;
}

int below_max (unsigned char c, int k)
{
  if (c <= 254)
    return k + 1;
  return k;
}

int guarded (int *a, int m)
{
  int s = 0;
  if (m > 2)
    for (int i = 2; i < m; i++)
      s += a[i];
  return s;
}

/* may_be_zero `m <= 5' against the guard `m > 5': only the combined
   comparison (fold of TRUTH_AND / TRUTH_OR on the same operands) proves
   it false.  */
void zero_tail (char *a, unsigned long m)
{
  if (m > 5)
    {
      a[0] = 1;
      for (unsigned long i = 6; i < m; i++)
        a[i] = 0;
    }
}
