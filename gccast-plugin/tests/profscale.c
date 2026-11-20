/* GCC >= 14 pass_rebuild_frequencies (rebuild_frequencies1) re-estimates
   an inconsistent profile after IPA inlining and rewrites the ENTRY
   count; the node count keeps the old one, and the execute_fixup_cfg of
   pass_cleanup_cfg_post_optimizing (dump "optimized") scales every count
   by node count / ENTRY count.  outer: inner returns 0, ccp2 folds the
   inlined `r < 0` exit and leaves the loop's counts inconsistent */
extern void init (void *);
extern void put (int);
extern int get (int);

static int inner (void *p, int m)
{
  int s = 0;
  for (int i = 0; i < m; i++)
    {
      init (p);
      for (int j = 0; j < 8; j++)
        s += get (j);
      put (s);
    }
  return 0;
}

int outer (void *p, int m, int n)
{
  int r = 0;
  for (int k = 0; k < n; k++)
    {
      r = inner (p, m);
      if (r < 0)
        break;
    }
  return r;
}

int flat (int n)
{
  int s = 0;
  for (int i = 0; i < n; i++)
    s += get (i);
  return s;
}
