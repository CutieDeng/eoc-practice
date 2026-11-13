/* dm1: a % b has the range [-|b|+1, |b|-1] (operator_trunc_mod), exported
   by GCC 15's dom2.  dm2: (x << 3) % 8 is known zero through
   bit_value_binop's power-of-2 modulo (GCC 15).  dm3: a nonnegative
   dividend divided by 4 as a right shift (GCC >= 13) and GCC 12's
   (int) X & C -> (int) (X & C).  dm4: a pointer difference, an
   EXACT_DIV_EXPR by 4, as a right shift (GCC 15).  */
int dm1 (int n, int m, int a, int b, int *q)
{
  int s = 0;
  for (int i = 0; i < n; ++i)
    {
      int j = 0;
      do
        s = s + q[j] + a / b;
      while (++j < m);
      s = s + a % b;
    }
  return s;
}
int dm2 (int x) { int y = x << 3; return y % 8; }
int dm3 (unsigned u) { int y = (int) ((u >> 1) & ~7u); return (y / 4) & 1; }
long dm4 (int *a, int *b)
{
  int *p = (int *) ((unsigned long) a & -16UL);
  int *q = (int *) ((unsigned long) b & -16UL);
  long d = q - p;
  return d & 3;
}
