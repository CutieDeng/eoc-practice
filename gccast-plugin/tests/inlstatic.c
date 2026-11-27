/* A static local of an inlined callee: expand_call_inline's remap_blocks
   (remap_decls) adds every non-external static VAR_DECL of the callee's
   blocks to the caller's local_decls, after the parameter copies and
   before the return variable; add_local_variables skips them
   (can_be_nonlocal).  unused_s is removed from the callee before inlining
   (remove_unused_locals) and does not reach the caller.  */
extern void take (const int *, const int *, int);
extern void sink (const int *);

static int setup (int n)
{
  static const int rate = 8000;
  static const int chans = 2;
  static int unused_s;
  int k = n + 1;
  take (&rate, &chans, k);
  {
    static const int inner = 7;
    sink (&inner);
  }
  return k;
}

int main (int argc, char **argv)
{
  int r = setup (argc);
  return r + (argv != 0);
}
