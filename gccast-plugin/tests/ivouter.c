/* ivopts on an outer loop after the inner loop's rewrite: the inner
   address became a TARGET_MEM_REF whose base is computed in the inner
   body; find_interesting_uses_address fails on it in the outer loop and
   for_each_index records its base and indices (idx_record_use), so the
   base is a nonlinear use at its definition.  Also GCC >= 14's two
   conversions in a row ((outer:M)(inter:N) a:O, truncation of a
   sign-extension), A + (-B) -> A - B and 0 - X -> -X on candidate
   bases and exit bounds, and CCP not looking through definitions that
   are simulated again (valueize_op_1) inside the matcher */
extern void use (int);
extern void sink (unsigned char *);

void rows (const int *m, int n)
{
  for (int r = 0; r < n; r++)
    {
      int s = 0;
      for (int k = 0; k < 4; k++)
        s += m[4 * r + k];
      use (s);
    }
}

void plane (unsigned char *d, int ls, int w, int h)
{
  for (int i = 0; i < 50; i++)
    {
      for (int y = 0; y < h; y++)
        for (int x = 0; x < w; x++)
          d[y * ls + x] = x + y + i * 3;
      sink (d);
    }
}

long cols (const long *m, long n, long stride)
{
  long t = 0;
  for (long c = 0; c < n; c++)
    for (long r = 0; r < 8; r++)
      t += m[r * stride + c];
  return t;
}
