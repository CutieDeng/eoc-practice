/* jump threading into a loop whose condition repeats an earlier test:
 build_cfg's cleanup runs before the loops exist (no single-entry
 forwarder), a self-loop gets its preheader by edges (the latch edge
 leaves the split block), and remove_forwarder_block hands a forwarder
 latch to its predecessor */
extern int g1 (void), g2 (void), g3 (void);

void f_hdr (int c, int d)
{
  int x;
  if (c)
    x = 1;
  else if (d)
    x = 2;
  else
    x = 3;
  if (x == 2)
    g1 ();
  for (;;)
    {
      if (x == 2)
        break;
      if (g2 ())
        break;
    }
  g3 ();
}
