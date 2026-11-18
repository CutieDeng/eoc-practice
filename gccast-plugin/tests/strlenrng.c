/* fold_stmt's gimple_fold_builtin_strlen: an argument with no known string
   length gives the result the range [0, PTRDIFF_MAX - 2] (forwprop1;
   "Global Exported" in GCC 15).  The range stays with the name across
   release_ssa's renumbering, so forwprop2 does not export it again.
   match.pd's (p +p a) +p b -> p +p (a + b): forwprop on a single-use
   inner sum, and CCP following VARYING definitions after ivopts rewrote
   `dst + len` in the copy loop.  */
extern unsigned long strlen (const char *);

unsigned long append (char *dst, const char *src, unsigned long size)
{
  unsigned long len = strlen (dst);
  char *p = dst + len;
  while (*src != 0 && len < size - 1)
    {
      *p++ = *src++;
      len++;
    }
  dst[len] = 0;
  return len;
}

unsigned long both (const char *s, int f)
{
  unsigned long n = f ? strlen (s) : strlen (s + 1);
  return n + 1;
}

char *offset2 (char *p, unsigned long a, unsigned long b)
{
  char *q = p + a;
  return q + b;
}

/* The inner POINTER_PLUS has a second use: (plus a b) may not become a
   new statement (:s), so nothing changes.  */
char *offset2used (char *p, unsigned long a, unsigned long b, char **o)
{
  char *q = p + a;
  *o = q;
  return q + b;
}

/* get_range_strlen on a PHI whose arguments all have no known length
   fails as a whole: the same fallback range.  */
unsigned long pick (const char *a, const char *b, int f)
{
  const char *s = f ? a : b;
  return strlen (s);
}
