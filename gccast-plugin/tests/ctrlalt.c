/* GCC 12's CFG cleanup (cleanup_call_ctrl_altering_flag) clears the
   control-altering flag of a leaf call even when it is noreturn (abort);
   execute_fixup_cfg's fixup_noreturn_call then sets it again and requests
   TODO_cleanup_cfg.  GCC 13 and later keep the flag on noreturn calls.
   drive: after IPA inlining of fill, the loop latch only held the clobber
   of `finished` (no longer address-taken), and the cleanup GCC 12 runs at
   fixup_cfg3 removes the empty latch forwarder.  */
#include <stdlib.h>
extern int get (int);
extern void put (int);

static int fill (int *f, int n)
{
  int s = 0;
  for (int i = 0; i < n; i++)
    s += get (i);
  *f = get (n);
  if (*f < 0)
    abort ();
  return s;
}

int drive (int n)
{
  int r = 0;
  while (1)
    {
      int finished = 0;
      put (r);
      r += fill (&finished, n);
      if (finished)
        break;
    }
  return r;
}

int plain_abort (int x)
{
  if (x == 3)
    abort ();
  put (x);
  return x + 1;
}

/* modref propagation after IPA inlining: the calls of an inlined callee
   (small_f -> use_f) have already collapsed the caller's summary when the
   propagation starts, so merging the collapsed big_f changes nothing and
   the summary stays (with_inlined); without it the merge changes the
   summary, which is then removed as useless (no_inlined, only_big).  */
extern void use_f (char *, int);
static int big_f (int a) { char buf[1024]; char b2[64]; use_f (buf, a); use_f (b2, a); return buf[0] + b2[1]; }
static int small_f (int a) { char buf[16]; use_f (buf, a); return buf[0]; }
int no_inlined (int x) { char own[8]; use_f (own, x); int r = 0; r += big_f (x); return r + own[0]; }
int with_inlined (int x) { char own[8]; use_f (own, x); int r = big_f (x); r += small_f (x); return r + own[0]; }
int only_big (int x) { int r = big_f (x); return r; }
