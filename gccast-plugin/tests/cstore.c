/* pass_cselim: cond_store_replacement and the single-store case of
   cond_if_else_store_replacement; dom matches MEM[&x] references with x */
extern int g (int);
extern void take (int *);
extern int force;

/* half diamond: a store to a local non-addressable array element (the
   array is indexed by a variable, so SRA leaves it) */
int
f (int n)
{
  int i, s = 0;
  struct { const char *d; unsigned char r; } os[2] = { { "a", 1 }, { "b", 2 } };
  if (n < 0)
    return 0;
  if (force)
    os[1].r = 0;
  for (i = 0; i < 2; i++)
    s += g (os[i].r);
  return s;
}

/* a store through a pointer after a dominating store to it */
void
h (int *p, int c, int a)
{
  *p = a;
  if (c)
    *p = 5;
}

/* a store through a pointer without a dominating access: kept */
void
k (int *p, int c)
{
  if (c)
    *p = 5;
}

/* both arms store to the same location */
void
m (int *p, int c, int a, int b)
{
  if (c)
    *p = a;
  else
    *p = b;
}

/* an addressable local: kept */
int
q (int c)
{
  int x = 1;
  take (&x);
  if (c)
    x = 2;
  return x;
}

/* a local array indexed by a variable: the store may trap, kept */
int
r (int c, int i, int j)
{
  int a[4] = { 1, 2, 3, 4 };
  if (c)
    a[i] = 0;
  return g (a[j]);
}

/* a call between the dominating store and the conditional one starts a
   new phase: kept */
void
t (int *p, int c, int a)
{
  *p = a;
  g (1);
  if (c)
    *p = 5;
}
