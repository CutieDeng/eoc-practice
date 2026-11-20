/* GCC 12 DOM: evrp_range_analyzer (update_global_ranges) stores the
   range of each statement result and PHI at its definition in the SSA
   range info; ccp4's bit-CCP then sees the nonzero bits of the dead
   `_2 = ivtmp' copy ivopts left (h > 0 there) and keeps it */
extern void work (int, int);

void f_nest (int n, int h, int w)
{
  for (int i = 0; i < n; i++)
    for (int y = 0; y < h; y++)
      for (int x = 0; x < w; x++)
        work (x, y + i);
}
