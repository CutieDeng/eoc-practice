/* Points-to of address-taken locals (pass_build_ealias / pass_build_alias):
   a call clobbers or reads a local only when it escaped (ESCAPED) or its
   address is passed to that call; the callee's modref EAF flags decide
   whether an argument escapes.  */
extern void ext (void *);
extern int ext_size (void *);
extern void *g_ptr;
extern void use_n (int);

static __attribute__((noinline)) void init_box (int **box, int n)
{
  *box = (int *) 0 + n;
}

int no_escape (int n)
{
  int *box;
  init_box (&box, 3);
  int *p = box;
  ext_size (0);
  return (p == box) + n + ext_size (box);
}

int ext_escape (int n)
{
  int v = n;
  ext (&v);
  int a = v;
  ext (0);
  return a + v;
}

int global_escape (int n)
{
  int v = n;
  g_ptr = &v;
  int a = v;
  ext (0);
  return a + v;
}

int indirect_escape (int n)
{
  int v = n;
  int *slot[1];
  slot[0] = &v;
  ext (slot);
  int a = v;
  ext (0);
  return a + v;
}

int param_escape (int **out, int n)
{
  int v = n;
  *out = &v;
  int a = v;
  ext (0);
  return a + v;
}

int direct_only (int n)
{
  int v;
  init_box ((int **) &v, 1);
  int a = v;
  ext (0);
  return a + v;
}
