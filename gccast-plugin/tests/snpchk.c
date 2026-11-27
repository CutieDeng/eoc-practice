/* gimple_fold_builtin_snprintf_chk at lower (fold_stmt on built-in calls,
   gimple-low.cc): with _FORTIFY_SOURCE the call is
   __builtin___snprintf_chk (buf, 64, 0, 64, fmt, ...) (flag 0 in the
   Darwin headers); with a constant
   length no greater than the object size it becomes
   __builtin_snprintf (buf, 64, fmt, ...), keeping the lhs when the result
   is used.  The flag must be 0 unless the format is "%s" or has no `%'.  */
#define _FORTIFY_SOURCE 2
#include <stdio.h>

extern void put (const char *);

int named (int a, int b)
{
  char buf[64];
  int n = snprintf (buf, sizeof buf, "a=%d b=%d", a, b);
  put (buf);
  return n;
}

void plain (const char *s)
{
  char buf[32];
  snprintf (buf, sizeof buf, "%s", s);
  put (buf);
}

int over (int a)
{
  char buf[16];
  int n = snprintf (buf, 32, "%d", a);
  put (buf);
  return n;
}
