/* hotplugtest-shaped argument parsing.  forwprop1 propagates the
   addresses argv + 8 / + 16 / + 24 into the loads and releases each
   definition when it removes it (release_defs during the walk), so the
   free list holds them in walk order and ethread's new PHIs take the
   versions from its top.  ethread threads argc <= 1 past the argc > 2 test
   and merges the remaining block into its predecessor; the degenerate
   virtual PHI is propagated by SET_USE only, so the loads keep their
   positions in argv's immediate-use list (modref1 visits the most recently
   updated statement first).  */
extern long strtol (const char *, char **, int);
extern int start (int, int, int);

int parse (int argc, char **argv)
{
  int a = argc > 1 ? (int) strtol (argv[1], 0, 0) : -1;
  int b = argc > 2 ? (int) strtol (argv[2], 0, 0) : -1;
  int c = argc > 3 ? (int) strtol (argv[3], 0, 0) : -1;
  return start (a, b, c);
}
