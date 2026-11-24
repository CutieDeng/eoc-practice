/* String copy builtins folded in lowering (gimple-fold.cc, the delayed
   fold of gimplified builtin calls): __strcpy_chk with a constant string
   shorter than the object becomes strcpy, then memcpy (len + 1); a string
   not known to fit becomes __memcpy_chk; an all-ones size gives strcpy
   directly; __stpcpy_chk with an ignored result becomes __strcpy_chk;
   __strncpy_chk with LEN <= SIZE becomes strncpy, a constant string that
   covers LEN memcpy; strcpy with a used result keeps it on memcpy; bzero
   becomes memset.  */
#include <stddef.h>
extern void sink (char *);
extern char *src_of (int);

void copies (int k)
{
  char buf[64];
  char tiny[4];
  char *s = src_of (k);
  char *r;
  __builtin___strcpy_chk (buf, "quit", sizeof buf);
  sink (buf);
  __builtin___strcpy_chk (buf, s, sizeof buf);
  sink (buf);
  __builtin___strcpy_chk (tiny, "toolong", sizeof tiny);
  sink (tiny);
  __builtin___strcpy_chk (s, "x", (size_t) -1);
  __builtin___stpcpy_chk (buf, "ab", sizeof buf);
  sink (buf);
  __builtin___strncpy_chk (buf, s, 10, sizeof buf);
  sink (buf);
  __builtin___strncpy_chk (buf, "abc", 3, sizeof buf);
  sink (buf);
  __builtin___strncpy_chk (buf, s, 100, sizeof buf);
  sink (buf);
  r = __builtin_strcpy (buf, "hi");
  sink (r);
  /* boundaries: a string exactly as long as the object (known_lower is
     strict), __stpcpy_chk not known to fit, LEN equal to SIZE, a string
     whose size equals LEN */
  __builtin___strcpy_chk (tiny, "abcd", sizeof tiny);
  sink (tiny);
  __builtin___stpcpy_chk (tiny, "wxyz", sizeof tiny);
  sink (tiny);
  __builtin___strncpy_chk (buf, s, sizeof buf, sizeof buf);
  sink (buf);
  __builtin___strncpy_chk (buf, "abc", 4, sizeof buf);
  sink (buf);
  __builtin_bzero (buf, sizeof buf);
  sink (buf);
}
