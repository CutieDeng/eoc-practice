/* ivopts exit-test elimination with a pointer candidate: the loop counts
   argc down and steps argv by one pointer; the exit test argc != 0 is
   replaced by argv != bound, the bound computed in the preheader from
   the niter expression.  */
extern int match (const char *);
extern void use (int);

int scan (int argc, char **argv)
{
  int v = 0;
  --argc;
  ++argv;
  while (argc)
    {
      if (match (*argv))
        {
          v++;
          --argc;
          ++argv;
        }
      else
        return 1;
    }
  use (v);
  return 0;
}
