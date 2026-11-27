/* gimplify_init_constructor's promotion of a const aggregate to a static
   needs !DECL_REGISTER and, at the default -fmerge-constants,
   !TREE_ADDRESSABLE (12.5 and 15.2): idx's array is indexed by a
   variable and addr's has its address taken, so the C front end marks
   both addressable; reg is declared register.  None is promoted: the
   initializer is copied from the constant pool or stored element by
   element.  */
extern void take (const int *);
extern void see (int, int);

int idx (int i)
{
  const int t[6] = { 3, 1, 4, 1, 5, 9 };
  return t[i];
}

void addr (void)
{
  const int u[4] = { 1, 2, 3, 4 };
  take (u);
}

void reg (void)
{
  register const struct { int a, b; } r = { 5, 6 };
  see (r.a, r.b);
}
