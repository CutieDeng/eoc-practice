/* pass_early_object_sizes / pass_object_sizes: sizes of SSA pointers
   (PHIs of offsets into a global array, a negative offset, allocation and
   pass-through calls, a pointer advanced in a loop), the MIN_EXPR of the
   early pass for a subobject, the trailing-member tests of 12.5 and 15.2,
   a memcpy_chk folded once its size is known to be unknown */
#include <stdlib.h>
#include <string.h>

struct U { int n; char t[]; };
struct T { char a[4]; struct U u; };
struct S { int a; char buf[8]; char tail[]; };
extern void use (unsigned long);
extern void sink (char *);
extern char gbuf[32];

void f_phi (int c)
{
  char *p = c ? gbuf + 8 : gbuf + 16;
  use (__builtin_object_size (p, 0));
  use (__builtin_object_size (p, 2));
  char *q = p - 4;
  use (__builtin_object_size (q, 0));
  use (__builtin_object_size (q, 2));
}

void f_alloc (const char *s, unsigned long n)
{
  char *m = malloc (24);
  char *r = memcpy (m, s, 20);
  use (__builtin_object_size (r + 3, 0));
  sink (r);
  char *z = calloc (3, 5);
  use (__builtin_object_size (z, 1));
  char *v = malloc (n);
  use (__builtin_object_size (v, 0));
  char *d = strdup ("hello");
  use (__builtin_object_size (d, 0));
  sink (z); sink (v); sink (d);
}

unsigned long f_loop (int n)
{
  char *p = gbuf;
  unsigned long s = 0;
  for (int i = 0; i < n; i++)
    {
      p += 2;
      s += __builtin_object_size (p, 2);
    }
  return s;
}

void f_flex (struct T *t, struct S *s)
{
  use (__builtin_object_size (&t->u, 1));
  use (__builtin_object_size (s->buf, 1));
  use (__builtin_object_size (s->tail, 1));
  use (__builtin_object_size (&s->buf[2], 3));
}

void f_chk (char *dst, const char *src, unsigned long n)
{
  memcpy (dst, src, n);
  memcpy (gbuf + 4, src, n);
}
