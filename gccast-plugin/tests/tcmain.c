/* Shapes of transcode.c main.
   - IPA "inline into all callers": setup_graph (a large frame) called
     once from setup_all, itself called once from main.  The stack frame
     growth check (caller_growth_limits) first refuses setup_graph into
     setup_all; once setup_all is inlined into main (whose own frame,
     msg, is larger) the limit and the estimate are taken from main (the
     inlined_to chain) and it passes.
   - ifcombine of `!g || (!o | !i)': the second condition `_b == 0' on a
     _Bool folds to `!_b' (fold_binary), so the inverted combination
     gimplifies to `g == 0B | _b'.
   - ivopts (GCC 15): the conversion of an unsigned counter whose range
     dom2 exported ([0, UINT_MAX - 1]) is an induction variable
     (scev_var_range_cant_overflow), so the scaled offsets get ivtmp
     candidates; GCC 12 exports no range there.  */
#include <stdio.h>
struct ctx { unsigned n; void **items; struct st *s; };
struct st { int a, b, c; };
extern void *alloc_io (void);
extern void *alloc_graph (void);
extern int configure (void *, const char *);
extern void release (void *);
extern void use_st (struct st *, void *);
extern struct ctx *get_ctx (void);

static int setup_graph (int k, const char *spec)
{
  char args[512];
  char buf[64];
  void *o = alloc_io ();
  void *i = alloc_io ();
  void *g = alloc_graph ();
  int ret;
  if (!o || !i || !g)
    {
      ret = -12;
      goto end;
    }
  snprintf (args, sizeof args, "k=%d:%s", k, spec);
  snprintf (buf, sizeof buf, "%d", k);
  ret = configure (g, args);
  if (ret >= 0)
    ret = configure (g, buf);
 end:
  release (i);
  release (o);
  return ret;
}

static int setup_all (struct ctx *c)
{
  unsigned i;
  int ret;
  for (i = 0; i < c->n; i++)
    {
      ret = setup_graph (i, "spec");
      if (ret)
        return ret;
    }
  return 0;
}

int main (void)
{
  struct ctx *c = get_ctx ();
  unsigned i;
  char msg[1024];
  int ret = setup_all (c);
  snprintf (msg, sizeof msg, "%u streams", c->n);
  puts (msg);
  if (ret < 0)
    return 1;
  for (i = 0; i < c->n; i++)
    use_st (&c->s[i], c->items[i]);
  return 0;
}
