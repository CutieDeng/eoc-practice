/* DSE with modref summaries:
   - stmt_kills_ref_p: a call whose summary kills (always stores) the
     whole object, without reading it first, kills an earlier store;
   - dse_optimize_call: a call whose summary allows DSE (try_dse) is
     removed when every store it makes is dead.  */
extern void ext (void *);
extern int get (void);

static __attribute__((noinline)) void set_int (int *p, int x) { *p = x; }
static __attribute__((noinline)) void bump (int *p) { *p = *p + 1; }
static __attribute__((noinline)) void maybe_set (int *p, int c) { if (c) *p = 1; }
int g_flag;
static __attribute__((noinline)) void set_ext (int *p) { *p = 2; g_flag = 1; }
static __attribute__((noinline)) int set_ret (int *p) { *p = 3; return 4; }

static __attribute__((noinline)) void set_then_add (int *p, int *q) { *p = 1; *p += *q; }

int self_copy (int n, int *r)
{
  int v = n;
  set_then_add (&v, &v);
  ext (&v);
  return v + *r;
}

int killed_store (int n)
{
  int v = n;
  set_int (&v, 5);
  ext (&v);
  return v;
}

int read_first (int n, int *q)
{
  int v = n;
  bump (&v);
  ext (&v);
  return v + *q;
}

int cond_store (int n, int c)
{
  int v = n;
  maybe_set (&v, c);
  ext (&v);
  return v;
}

int dead_call (int n)
{
  int v;
  set_int (&v, n);
  return n + 1;
}

int side_effect_call (int n)
{
  int v;
  set_ext (&v);
  return n;
}

int used_result (int n)
{
  int v;
  return set_ret (&v) + n;
}

int unused_result (int n)
{
  int v;
  set_ret (&v);
  return n;
}
