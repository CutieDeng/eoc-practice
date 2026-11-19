/* Fortified snprintf: __builtin_object_size of a whole local array is
   folded in the inlined copy (fold_marked_statements), then ccp2's
   fold_stmt turns __builtin___snprintf_chk with flag 0 and len <= size
   into __builtin_snprintf; a direct call with constant sizes is folded
   at lowering.  Compared up to strlen1 (gimple-ssa-sprintf, which checks
   every snprintf call, is not ported).  */
extern void use (char *);

static inline char *fmt (char *buf, long v)
{
  if (v == -1)
    __builtin___snprintf_chk (buf, 32, 0, __builtin_object_size (buf, 1), "NONE");
  else
    __builtin___snprintf_chk (buf, 32, 0, __builtin_object_size (buf, 1), "%ld", v);
  return buf;
}

void f1 (long a) { char b[32]; use (fmt (b, a)); }
void f2 (long a, long c) { char b[32], d[32]; use (fmt (b, a)); use (fmt (d, c)); }
void f3 (char *p) { __builtin___snprintf_chk (p, 8, 0, 16, "x"); }
void f4 (char *p, int n) { __builtin___snprintf_chk (p, 16, 1, 8, "%d", n); }
