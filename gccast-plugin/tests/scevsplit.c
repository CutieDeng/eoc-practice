/* sccp's final_value_replacement_loop splits the exit edge of a loop
   with a known iteration count when the exit block has several
   predecessors (split_loop_exit_edge), before looking at any PHI: the
   inner loop (inside the device loop) exits to the block the r > 0 and
   r > 1 guards also reach,
   and the new block keeps the virtual PHI's copy.  Later forwprop4
   folds the ivopts bound (unsigned long) (_A + C) + 1 to
   (unsigned long) (_A + C + 1), ((T)(A)) + CST -> (T)(A + CST), since
   the range DOM stored for _A + C cannot overflow.  */
extern int get (unsigned char *, unsigned long);
extern void out (int);

void show (int **devs, int verbose)
{
  int *dev;
  int i = 0, j = 0;
  unsigned char path[8];
  while ((dev = devs[i++]) != 0)
    {
      int r = get (0, *dev);
      if (r < 0)
        {
          out (-2);
          return;
        }
      out (r);
      r = get (path, sizeof (path));
      if (r > 0)
        {
          out (path[0]);
          for (j = 1; j < r; j++)
            out (path[j]);
        }
      if (verbose)
        out (-1);
    }
}
