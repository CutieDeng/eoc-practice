/* LOOPS_NEED_FIXUP and the order of sibling loops.  fix_loop_structure
   runs flow_loops_find on the existing structures: every loop is removed
   from the tree and added again in RPO, each prepended to its parent's
   list, so siblings end up in reverse RPO.  remove_edge (irreducible
   regions not marked) and a CFG cleanup that changed something set the
   flag.  Here threading the k == 1 test (k = c ? 2 : 1) sends the c edge
   that is visited first to the else loop, which reverses the RPO of the
   two loop headers; the loop tree order (cfg: 3 2 1) becomes 3 1 2, and
   lim2's preheader / latch blocks are numbered in that order.  */
extern void use (int);
extern void use2 (int);
extern int get (void);
void f (int n, int m, int c)
{
  int k = c ? 2 : 1;
  use (k);
  if (k == 1)
    for (int i = 0; i < n; i++)
      use (i);
  else
    for (int j = 0; j < m; j++)
      use2 (j);
  for (int q = get (); q; q = get ())
    use (q);
}
