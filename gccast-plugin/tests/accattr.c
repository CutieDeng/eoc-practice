/* pass_waccess::check_call_access: calls whose function type carries an
   "access" specification query compute_objsize (ostype 1) for each pointer
   argument named by it, in argument order, after check_builtin and before
   the deallocation checks.  Array and VLA parameters (internal "^" forms),
   attribute access with and without a size operand, a null pointer, a
   pointer through a PHI, an indirect call through a typed pointer */
#include <stdlib.h>
#include <string.h>

extern void arr4 (int a[4], int b[4]);
extern void arrs (int n, int a[static 8]);
extern void vla (int n, int a[n]);
extern void unb (int a[]);
__attribute__ ((access (read_only, 1, 2))) extern void rd (const void *, unsigned long);
__attribute__ ((access (write_only, 2))) extern void wr (int, char *);
__attribute__ ((access (read_write, 1), access (read_only, 3, 2))) extern void rw (char *, int, const char *);
__attribute__ ((access (none, 1))) extern void none (void *);
extern void sink (void *);
typedef void (*arrfn) (int a[4], int b[4]);
typedef __attribute__ ((access (read_only, 1, 2))) void rdfn (const void *, unsigned long);

int g4[4], g8[8];
char gbuf[32];

void f_arr (int *p)
{
  int l[4];
  arr4 (l, g4);
  arr4 (g8 + 1, p);
  arr4 (p, p);
  sink (l);
}

void f_static (int n)
{
  int *m = malloc (n * sizeof (int));
  arrs (n, m);
  arrs (n, g8);
  vla (n, m);
  vla (3, g8 + 2);
  unb (m);
  free (m);
}

void f_attr (int c, const char *s)
{
  char *p = c ? gbuf + 4 : gbuf + 12;
  rd (p, 8);
  wr (1, p);
  rw (p, 4, s);
  rw (gbuf, c, p + 1);
  none (p);
  none (0);
  rd (0, 0);
}

void f_ind (arrfn fp, int *q)
{
  fp (g4, q);
  fp (q, q + 2);
}

void f_ind2 (rdfn *fp, const char *s, int c)
{
  const char *p = c ? s : gbuf + 2;
  fp (p, 4);
  fp (gbuf + 2, 8);
  fp (s, 1);
}

void f_str (char *d, const char *s, unsigned long n)
{
  char *t = malloc (n);
  rd (s, strlen (s));
  rd (t, n);
  memcpy (d, t, n);
  rw (d, (int) n, t);
  free (t);
}
