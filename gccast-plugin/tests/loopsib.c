/* estimate_loops: estimate_loops_at_level walks the sons of a loop in
   their inner / next list order (the later-discovered sibling first);
   the "cyclic probability" lines of the inner headers show the order */
extern int more (int);
extern void work (int, int, int);

void f_sib (void)
{
  int i = 0;
  do
    {
      int j = 0;
      do
        {
          int k = 0;
          do
            {
              work (i, j, k);
              k++;
            }
          while (more (k));
          j++;
        }
      while (more (j));
      j = 0;
      do
        {
          int k = 0;
          do
            {
              work (j, k, i);
              k++;
            }
          while (more (k + 1));
          j++;
        }
      while (more (j + 1));
      i++;
    }
  while (more (i));
}
