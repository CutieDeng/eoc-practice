/* A constructor whose static helper (called once) has a loop with a
   conditional store: both are inlined into _sub_I_65535_1 in one
   transform; update_ssa runs inside the CFG cleanup, before the blocks
   are merged and renumbered, so the new virtual PHIs are numbered in the
   inlined blocks' order.  */
extern const char *lookup (int);
extern char *copy (const char *);
extern const char **table;
int count;
static int ready;

static void setup (void) __attribute__ ((constructor));
static void teardown (void) __attribute__ ((destructor));

static int fill (int n)
{
  int ok = 1;
  for (int i = 0; i < n; i++)
    {
      const char *v = lookup (i);
      table[i] = v ? copy (v) : 0;
      ok &= table[i] != 0;
    }
  return ok;
}

static void setup (void)
{
  if (!ready)
    ready = fill (count);
}

static void teardown (void)
{
  ready = 0;
}

int is_ready (void)
{
  return ready;
}
