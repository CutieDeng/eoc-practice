/* gimple_fold_builtin_memory_chk for __memset_chk and
   gimple_fold_builtin_memset: a store at lowering, memset after CCP
   (its node introduced in profile_estimate), an overflowing call kept */
#include <string.h>
extern void use (void *);

void f_int (void)
{
  int x;
  memset (&x, 0, sizeof x);
  use (&x);
}

void f_ccp (int k)
{
  char buf[64];
  char *p = buf + 8;
  memset (p, k, 16);
  use (buf);
}

void f_over (void)
{
  char buf[8];
  char *p = buf + 4;
  memset (p, 0, 16);
  use (buf);
}
