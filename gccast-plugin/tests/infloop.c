/* profile_estimate's connect_infinite_loops_to_exit: a loop with no path
   to the exit gets a fake edge (probability never) from the block
   dfs_find_deadend picks to EXIT, so the post-dominators, the loop exits
   and determine_unlikely_bbs see a path to the exit.  */
extern int get (void);
extern void put (int);
extern int ready (int);

void serve (void)
{
  for (;;)
    {
      int c = get ();
      if (c > 10)
        put (c);
      else
        put (-c);
    }
}

int either (int n)
{
  if (n < 0)
    return get ();
  for (;;)
    {
      if (ready (n))
        put (n);
      n = n + 1;
    }
}

void nested (int n)
{
  for (;;)
    {
      int i = 0;
      while (i < n && ready (i))
        i = i + 1;
      if (i > 3)
        put (i);
      else
        put (n);
    }
}
