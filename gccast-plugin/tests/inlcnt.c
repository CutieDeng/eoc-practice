/* Block counts after IPA inlining of functions called once.  GCC 12.5:
   optimize_inline_calls requests TODO_rebuild_frequencies, so a guessed
   profile is re-estimated from the edge probabilities after the copy
   (estimate_bb_frequencies (true)), and fixup_cfg3 then scales every
   count by the node count over the new ENTRY count.  GCC 15.2 keeps the
   copied counts (scaled by call count / callee entry count).  */
static int count_pos (const int *p, int n)
{
  int c = 0;
  for (int i = 0; i < n; i++)
    if (p[i] > 0)
      c++;
  return c;
}

static int scan (const int *p, int n, int lim)
{
  int c = 0;
  for (int i = 0; i < n; i++)
    {
      if (p[i] > lim)
        break;
      c += p[i];
    }
  return c;
}

int once_in_branch (const int *p, int n, int k)
{
  if (k > 3)
    return count_pos (p, n) + k;
  return k;
}

int once_in_loop (const int *p, int n, int m)
{
  int t = 0;
  for (int j = 0; j < m; j++)
    if (p[j] != 0)
      t += scan (p, n, j);
  return t;
}
