/* lookup_avail_expr's alias walk in DOM: after the IPA-inlined search is
   threaded, the second load of C reuses the first one past a store to a
   global that does not clobber it */
extern void use (void *);
extern void report (int);
extern int sink (void *, int);
extern int tab[6];
extern int counter;

static int find (int k)
{
  for (int i = 0; i < 6; i++)
    if (tab[i] == k)
      return i;
  report (k);
  return -1;
}

int f_load (int k)
{
  void *c = 0;
  use (&c);
  void *x = c;
  counter = k;
  int r = find (k);
  if (r < 0)
    return -1;
  void *y = c;
  return sink (x, r) + sink (y, r);
}

/* IPA inlining merges find2's global loads into f_load2's summary, which
   stays useful (modref2 prints the past summary) */
static int find2 (int k)
{
  for (int i = 0; i < 6; i++)
    if (tab[i] == k)
      return i;
  report (k);
  return -1;
}

int f_load2 (int k)
{
  void *c = 0;
  use (&c);
  void *x = c;
  int r = find2 (k);
  if (r < 0)
    return -1;
  void *y = c;
  return sink (x, r) + sink (y, r);
}
