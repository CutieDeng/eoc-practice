/* gimple_fold_builtin_memory_op's aggregate copy: memcpy with a constant
   length becomes MEM <unsigned char[N]> = MEM <unsigned char[N]> */
#include <stdio.h>
#include <string.h>

struct S { int a, b, c; };
extern void use (const char *);
extern void uses (struct S *);

void f_snp (void)
{
  char buf[4];
  char big[32];
  snprintf (buf, sizeof buf, "???");
  snprintf (big, sizeof big, "a longer constant");
  use (buf);
  use (big);
}

void f_struct (const struct S *q)
{
  struct S s, t;
  t = *q;
  memcpy (&s, &t, sizeof s);
  uses (&s);
}

void f_str (void)
{
  char a[6];
  char b[10];
  memcpy (a, "hello", 6);
  memcpy (b, "ninechars", 10);
  use (a);
  use (b);
}

char *f_ret (void)
{
  static char out[6];
  return memcpy (out, "xyzw1", 6);
}
