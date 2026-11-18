/* Early inlining (pass_early_inline, want_early_inline_function_p) of
   functions declared inline at -O1: a callee is inlined when its growth
   (inlined size minus the call statement size) is at most 0, or at most
   --param early-inlining-insns (6) when it makes no calls, or with N calls
   when growth * (N + 1) is at most 6.  A static function not declared
   inline is never an early-inlining candidate at -O1.  The IPA inliner
   inlines grow7 and logged later (declared inline); they make no calls to
   external functions (the IPA modref summary merge after inlining keeps a
   summary that unknown calls collapse only at propagation, which the port
   does not model).  */
extern int ext (int, char *, unsigned long);
extern char *use (char *, char *);
extern int g1, g2, g3, gsink, gx;

/* growth -1: inlined */
static inline char *mk_err (char *buf, unsigned long size, int e)
{
  ext (e, buf, size);
  return buf;
}
/* growth 7: not inlined */
static inline int grow7 (int a)
{
  if (a == -1)
    g1 = a;
  else
    {
      g2 = a + 1;
      g3 = a ^ 5;
    }
  return a * 3 + (a >> 1);
}
static inline int add1 (int x) { return x + 1; }
static int plain (int x) { return x * 3; }
static inline int big (int *p, int n)
{
  int s = 0;
  for (int i = 0; i < n; i++)
    s += p[i] * p[i] + p[i];
  return s;
}
static inline int twice (int x) { return add1 (add1 (x)); }
static inline void put (int *p, int v) { *p = v; }
/* one call, growth 5: 5 * 2 > 6, not inlined */
static void note (int x) { gsink = x; }
static inline int logged (int x, int y) { note (x); return ((x * y + x - y) ^ (x >> 3)) + (y & x); }

char *f_err (int e) { char b[64]; return use (mk_err (b, 64, e), 0); }
int f_ts (void) { return grow7 (gx); }
int f_add (int x) { return add1 (x) + plain (x); }
/* one inlined body with a loop per function: GCC numbers the loops that
   inlining copies in expansion order, the port numbers loops in RPO */
int f_big (int *p, int n) { return big (p, n) + 1; }
int f_big2 (int *p, int n) { return n > 8 ? big (p, n - 1) : n; }
int f_twice (int x) { return twice (x) * 2; }
void f_put (int *p, int n) { put (p, n); put (p + 1, n + 1); }
int f_logged (void) { return logged (gx, 3); }
