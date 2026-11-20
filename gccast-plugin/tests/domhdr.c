/* thread_through_loop_header's peeling (tree-ssa-threadupdate.cc): every
   entry edge of a loop threads through the header to one block that
   dominates the latch.  The header is duplicated as the new preheader
   (set_loop_copy to the outer loop), and make_forwarder_block (target,
   mfb_keep_just) splits the target: its first half takes the back
   edges and becomes the latch, the second half the header.  A minimum
   search whose first iteration is known (dom3), the "first" flag idiom,
   a receive loop that breaks on two codes, a nested loop */
#include <stdlib.h>

extern void init (void);
extern void body (int);
extern int recv (int *);
extern void emit (int);

int best (const int *p)
{
  int b = 0;
  if (!p)
    return 44100;
  while (*p)
    {
      if (!b || abs (44100 - *p) < abs (44100 - b))
        b = *p;
      p++;
    }
  return b;
}

void first_flag (int n)
{
  int first = 1;
  for (int i = 0; i < n; i++)
    {
      if (first)
        init ();
      first = 0;
      body (i);
    }
}

int drain (int *s)
{
  int ret = 0;
  while (ret >= 0)
    {
      ret = recv (s);
      if (ret == -35 || ret == -541478725)
        break;
      if (ret < 0)
        return ret;
      emit (ret);
    }
  return ret == -541478725 ? 1 : 0;
}

int nested (const int **rows, int n)
{
  int t = 0;
  for (int i = 0; i < n; i++)
    {
      const int *p = rows[i];
      int b = 0;
      while (*p)
        {
          if (!b || *p < b)
            b = *p;
          p++;
        }
      t += b;
    }
  return t;
}
