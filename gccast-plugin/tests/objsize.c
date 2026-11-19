/* fold_call_expr in gimplify_call_expr: __builtin_object_size of an
   address folds once the argument is gimplified; strlen ranges at lower */
#include <stdio.h>
#include <string.h>

struct S { int a; char buf[8]; short pair[2][3]; };
extern char ext[];
char glob[16];
extern void use (unsigned long);
extern char *name (int);

void f_arr (int i)
{
  char arr[4];
  struct S s;
  use (__builtin_object_size (arr, 1));
  use (__builtin_object_size (&arr[1], 0));
  use (__builtin_object_size (&arr[7], 0));
  use (__builtin_object_size (s.buf, 1));
  use (__builtin_object_size (&s.buf[2], 0));
  use (__builtin_object_size (&s.pair[1][1], 1));
  use (__builtin_object_size (&s, 2));
  use (__builtin_object_size (s.buf, 3));
  snprintf (arr, sizeof arr, "%d", i);
  snprintf (s.buf, sizeof s.buf, "%d", i);
}

void f_glob (void)
{
  use (__builtin_object_size (glob + 3, 0));
  use (__builtin_object_size (ext, 0));
  use (__builtin_object_size (ext, 2));
  use (__builtin_object_size ("abcdef", 0));
  use (__builtin_dynamic_object_size (glob, 1));
}

int f_reg (int v)
{
  int x = v;
  use (__builtin_object_size (&x, 0));
  return x + 1;
}

unsigned long f_len (const char *s, int k)
{
  unsigned long n = strlen (s);
  n += strlen (name (k));
  return n;
}

int f_lenr (const char *s, int k)
{
  int r = k;
  r += strlen (s);
  r += strlen (name (r));
  return r;
}
