/* reassoc walks the post-dominator tree from EXIT.  GCC's post-dominators
   (calc_dfs_tree, reverse) give a block without successors a fake edge to
   EXIT, and then the block dfs_find_deadend reaches from each block that
   still cannot reach EXIT (an infinite loop).  The statements of such
   blocks are reassociated: the load has a lower rank than the mask, so
   p->bits[i] | mask is rewritten as mask | p->bits[i].  noexit: the loop leaves only
   through a noreturn call.  spin: an infinite loop with no exit.  */
extern int get (void);
extern void put (int);
extern void stop (void) __attribute__ ((noreturn));
struct set { int bits[32]; };

void noexit (struct set *p)
{
  for (;;)
    {
      int x = get ();
      if (x < 0)
        stop ();
      p->bits[(unsigned long) x >> 5] |= (int) (1u << (unsigned) (x & 31));
    }
}

void spin (struct set *p)
{
  for (;;)
    {
      int x = get ();
      put (p->bits[(unsigned long) x >> 5] & (int) (1u << (unsigned) (x & 31)));
    }
}
