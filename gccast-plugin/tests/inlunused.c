/* Inlining a parameter the callee never uses (setup_one_parameter: "If
   the value of argument is never used, don't care about initializing
   it"): with optimization, a register parameter without a default
   definition gets no init statement, and its VAR_DECL copy is an unused
   local that remove_unused_locals drops.  A non-register (aggregate)
   parameter is still initialized from the argument, and clobbered
   before the call statement; a non-register return variable is
   clobbered after the `lhs = retvar' that replaces the call (both under
   flag_stack_reuse; mk, as transcode.c's av_inv_q).  pick is inlined
   early; once (called once) by the IPA inliner, as mux.c's open_video
   with its unused AVFormatContext *oc.  */
extern void sink (int *);
struct pr { int a, b; };
struct big { int x[8]; };
extern void fill (struct big *, int);

static int pick (int unused, int *p)
{
  return *p + 1;
}

int f (int a, int *p)
{
  return pick (a * 3, p);
}

static void once (void *ctx, int *p, int n)
{
  for (int i = 0; i < n; i++)
    sink (p + i);
}

void drive (void *ctx, int *p, int n)
{
  once (ctx, p, n);
  sink (p);
}

static int agg_unused (struct pr s, int x)
{
  return x * 2;
}

int g (struct pr s, int x)
{
  return agg_unused (s, x);
}

static struct big mk (int a)
{
  struct big b;
  fill (&b, a);
  return b;
}

void put (struct big *p, int a)
{
  *p = mk (a);
}
