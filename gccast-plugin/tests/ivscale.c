/* determine_scaling_factor: the use costs of a loop are scaled by how
   much more often their block runs than the loop header (block
   frequencies against count_max, bounded by COST_SCALING_FACTOR_BOUND);
   here the outer loop gets its own IV for the inner exit bound */
extern void work (int, int);

void f_outer (int n, unsigned h, int w)
{
  for (int i = 0; i < n; i++)
    for (unsigned y = 0; y < h; y++)
      for (int x = 0; x < w; x++)
        work (x, y + i);
}

void f_two (int n, unsigned h, unsigned w)
{
  for (int i = 0; i < n; i++)
    for (unsigned y = 0; y < h; y++)
      for (unsigned x = 0; x < w; x++)
        work (x + i, y + i);
}
