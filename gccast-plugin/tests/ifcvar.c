/* ifcombine through boolean SSA definitions (gimple-fold.cc
   and_var_with_comparison / or_var_with_comparison): the outer condition
   tests a name defined as an IOR of comparisons.  drain: both
   (r == -35) || r < 0 and (r == -541478725) || r < 0 fold to r < 0, so
   the combination is r < 0; pick: (x == 3) && x > 0 is x == 3,
   (x == -5) && x > 0 is false, so the combination is x == 3.
   guard: after the inner loop's break r is -35 or -7; the true side of
   the IOR gives r that range for the ranger (GCC >= 13 DOM folds the
   outer r >= 0) but not for GCC 12's register_edge_assert_for.  */
extern int next (void);
extern void show (int);
extern void bad (int);

int drain (void)
{
  int ret;
  for (;;)
    {
      ret = next ();
      if (ret == -35 || ret == -541478725)
        break;
      if (ret < 0)
        break;
      show (ret);
    }
  return ret;
}

void pick (int x)
{
  if (x == 3 || x == -5)
    if (x > 0)
      show (x);
}

void guard (void)
{
  int r = 0;
  while (r >= 0)
    {
      r = next ();
      if (r == -35 || r == -7)
        break;
      if (r < 0)
        return;
      for (;;)
        {
          r = next ();
          if (r == -35 || r == -7)
            break;
          if (r < 0)
            return;
          show (r);
        }
      bad (r);
    }
}
