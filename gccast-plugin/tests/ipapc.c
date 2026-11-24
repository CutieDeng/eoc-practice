/* propagate_pure_const (IPA pure-const, after the inliner): die stores
   to a global and calls stop (noreturn; not abort, whose cold attribute
   makes die unlikely executed), so the local pass leaves it neither and
   then finds it noreturn; the propagation starts from the previously
   known state (noreturn: looping pure), ignores the store and the call
   (they cannot lead to return) and makes it looping pure, which the
   late local-pure-const and modref passes then see.  check calls it.
   level reads the global: the load ref keeps it pure.  */
extern void stop (int) __attribute__ ((noreturn));
int gv;

void die (int c)
{
  gv = c;
  stop (c);
}

int level (void)
{
  return gv;
}

int check (int n)
{
  if (n < 0)
    die (n);
  return n * 2;
}

int use (int n, int m)
{
  return check (n) + check (m);
}
