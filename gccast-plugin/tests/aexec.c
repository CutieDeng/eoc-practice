/* ae1: the inner loop's else block dominates the outer latch but not the
   inner latch; GCC 12.5 / 15.2 walk the outer loop first and take it as
   always executed in loop 1, so the trapping a / d leaves both loops.
   ae2: a do-while inner loop whose exit IV asks scev_probably_wraps_p
   for its own iteration count.  */
int ae1 (int n, int a, int d, int *q)
{
  int s = 0;
  for (int i = 0; i < n; ++i)
    {
      int j = 0;
      int c = 0;
      for (;;)
        {
          if (q[j] > 0)
            j = j + 1;
          else
            {
              int t = a / d;
              if (t > q[j])
                break;
              j = j + 2;
            }
          c = c + j;
        }
      s = s + c;
    }
  return s;
}
void ae2 (int n, int m, int *a, int *p, int *q)
{
  for (int i = 0; i < n; ++i)
    {
      int j = 0;
      do
        q[j] = *a * p[i];
      while (++j < m);
    }
}
