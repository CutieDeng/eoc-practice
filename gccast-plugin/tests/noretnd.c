/* ipa_merge_modref_summary_after_inlining: a caller that cannot return
   (it ends in exit; local-pure-const finds it noreturn) takes no
   non-determinism from an inlined callee (ignore_nondeterminism_p: a
   noreturn flag without flag_exceptions, the outer callers' flags
   combined in), and IPA pure-const makes it looping pure, so the
   propagation ignores its unknown calls too: modref2's past summary of
   run has side effects but is not non-deterministic.  setup is called
   once and too large for the early inliner, so the IPA inliner
   inlines it.  */
extern int step (int);
extern void report (const char *, int);
extern void exit (int) __attribute__ ((noreturn));

static int setup (int n)
{
  int r = step (n);
  if (r < 0)
    {
      report ("first", r);
      return r;
    }
  r = step (r + n);
  if (r < 0)
    {
      report ("second", r);
      return r;
    }
  r = step (r * 3);
  if (r < 0)
    {
      report ("third", r);
      return r;
    }
  r = step (r - n);
  if (r < 0)
    {
      report ("fourth", r);
      return r;
    }
  return r;
}

int run (int n)
{
  int r = setup (n);
  if (r < 0)
    exit (1);
  while (r > 0)
    r = step (r - 1);
  exit (r != 0);
}
