/* strlen1's %s length of a PHI (get_string_length over
   get_range_strlen_phi): an unknown string with a constant, two
   constants, two unknown strings, an array with a constant */
#include <stdio.h>
extern const char *name (int);
extern char buf[16];

void f_phi (int k, int j)
{
  const char *p = name (k);
  printf ("x=(%s)\n", p ? p : "?");
  printf ("y=(%s)\n", k ? "ab" : "cdef");
  const char *q = k > 3 ? name (1) : name (2);
  printf ("z=%s\n", q);
  printf ("w=%s\n", j > 5 ? buf : "longer one");
}
