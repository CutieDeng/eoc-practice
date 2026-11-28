/* niter: an IV whose initial value is a PHI of equal constants (made by
   preheader creation) has a constant iteration count
   (instantiate_parameters -> interpret_condition_phi); dse releases the
   trivially dead definitions it removes in its walk order */
extern int g (int);
extern int force;

void
f (int n)
{
  int i;
  if (n < 0)
    return;
  if (force)
    g (5);
  for (i = 0; i < 100; i++)
    {
      if (g (i) < 0)
        return;
      if (g (i + 7) < 0)
        return;
    }
}

/* a switch index cast (dead in 12.5 after forwprop) and a negation
   (dead after ccp) removed by dse1, then preheader creation takes a
   released version for its PHI */
int
k (char **argv, int argc)
{
  _Bool dbg = g (argc) != 0;
  char *old = 0;
  int i;
  switch (argv[1][1])
    {
    case 'a': g (1); break;
    case 'b': g (2); break;
    case 'c': g (3); break;
    }
  if (old == 0 && !dbg)
    g (4);
  if (force)
    g (6);
  for (i = 0; i < 3; i++)
    if (g (i) < 0)
      return 1;
  return 0;
}
