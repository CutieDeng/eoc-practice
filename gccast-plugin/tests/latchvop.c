/* disambiguate_loops_with_multiple_latches: find_subloop_latch_edge_by_ivs
   checks every PHI of the header, the virtual one included.  The inner
   loop's header gets two latch edges: one after a call (which defines the
   memory state), one after a load only, so the virtual PHI has the same
   argument (defined inside the loop) on both and no subloop latch is
   found; the latch edges are merged instead (Merged latch edges).  The
   outer loop has an exit (profile_estimate's fake exit edges for infinite
   loops are not ported).  */
extern int poll1 (void);
extern int check (int *);
extern int act (void);

void serve (int *s)
{
  for (;;)
    {
      for (;;)
        {
          s[0] = poll1 ();
          if (!check (s))
            continue;
          if (!(s[1] & 4))
            continue;
          break;
        }
      if (act ())
        return;
    }
}
