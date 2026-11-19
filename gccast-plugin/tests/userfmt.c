/* strlen1's printf check of user functions with attribute format (printf):
   get_user_idx_format */
#include <stdarg.h>

extern void mylog (void *ctx, int level, const char *fmt, ...)
  __attribute__ ((format (printf, 3, 4)));
extern int mycount (const char *fmt, ...)
  __attribute__ ((__format__ (__printf__, 1, 2)));
extern void myvlog (const char *fmt, va_list ap)
  __attribute__ ((format (printf, 1, 0)));
extern int myscan (const char *fmt, ...)
  __attribute__ ((format (scanf, 1, 2)));
extern void use (int);

void f_log (int x, const char *s, const char *fmt)
{
  mylog (0, 16, "plain text\n");
  mylog (0, 16, "x=%d s=%s\n", x, s);
  mylog (0, 16, "%c%%\n", x);
  mylog (0, 16, fmt, x);
}

int f_count (int x, unsigned char c)
{
  int a = mycount ("abc");
  int b = mycount ("%d", x);
  int d = mycount ("%u", c);
  use (a);
  use (b);
  return d;
}

void f_skip (const char *fmt, va_list ap, int *p)
{
  myvlog ("%d\n", ap);
  myscan ("%d", p);
}
