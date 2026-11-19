/* A - B -> A + (-B) for a wrapping B = X - Y (forwprop materializes
   Y - X); exit (0) gets no noreturn prediction; a local whose address
   only went to a function inlined at IPA time becomes an SSA name */
#include <stdlib.h>
extern void use (unsigned long);
extern void uses (const char *);
extern int next (void);
extern const char *names[4];

unsigned long f_rest (unsigned long a, unsigned long b)
{
  unsigned long d = a - b;
  use (d);
  return 4096 - d;
}

static int pick (const char **out, int k)
{
  for (int i = 0; i < 4; i++)
    if (next () == k)
      {
        *out = names[i];
        return 0;
      }
  return -1;
}

int main (int argc, char **argv)
{
  const char *name;
  if (argc < 2)
    exit (0);
  if (argc > 5)
    exit (1);
  if (pick (&name, argc) < 0)
    return 1;
  uses (name);
  return 0;
}
