/* modref IPA propagation (modref_propagate_in_scc), seen as the late
   modref's "Past summary": edges in reverse statement order; an
   unavailable callee collapses the summary and continues; an available
   callee merges its propagated summary and, once anything changed, the
   summary is removed unless useful_p (ecf, false) (parameter flags keep
   it).  */
extern void ext (void *);
extern int ext_size (void *);
int g_flag;

static __attribute__((noinline)) void bump (int *p) { *p = *p + 1; }
static __attribute__((noinline)) void set_box (int **b, int n) { *b = (int *) 0 + n; }
static __attribute__((noinline)) void set_ext (int *p) { *p = 2; ext (0); }
static __attribute__((noinline)) void set_glob (int *p) { *p = 2; g_flag = 1; }

int local_then_ext (int n)
{
  int v = n;
  bump (&v);
  ext (&v);
  return v;
}

int local_then_ext_flags (int n, int *q)
{
  int v = n;
  bump (&v);
  ext (&v);
  return v + *q;
}

int ext_then_local (int n)
{
  int v = n;
  ext (&v);
  bump (&v);
  return v;
}

int ext_only (int n)
{
  int v = n;
  ext (&v);
  ext (0);
  return v;
}

int collapsed_callee (int n)
{
  int v;
  set_ext (&v);
  return n;
}

int global_callee (int n)
{
  int v;
  set_glob (&v);
  return n;
}

int box_calls (int n)
{
  int *box;
  set_box (&box, n);
  return ext_size (box) + ext_size (box);
}
