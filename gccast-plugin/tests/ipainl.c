/* IPA inlining of functions declared inline (inline_small_functions at
   -O1, want_inline_small_function_p): mk_ts (growth 7, refused by the
   early inliner) goes into all three call sites and leaves the unit; huge
   (min growth over max-inline-insns-single 70) and twocall (not declared
   inline) stay calls; leaf is inlined into mid before mid is measured and
   inlined into f_mid.  mk_ts calls an external function: the modref
   summary merge after inlining tests usefulness on the IPA summaries.  */
extern int g1, g2, g3, gx, gy;
extern void sink (int);
extern int sn (char *, unsigned long, const char *, ...);
/* growth 7 at einline: refused early, taken by IPA (< 70) */
static inline char *mk_ts (char *buf, long ts)
{
  if (ts == -1) sn (buf, 32, "NOPTS");
  else sn (buf, 32, "%ld", ts);
  return buf;
}
/* big declared inline: growth over 70 */
static inline int huge (int *p, int n)
{
  int s = 0;
  for (int i = 0; i < n; i++)
    s += p[i] * 3 + p[i+1] * 5 + p[i+2] * 7 + p[i+3] * 11 + p[i+4] * 13 + p[i+5] * 17 + p[i+6] * 19 + p[i+7] * 23
         + p[i+8] * 29 + p[i+9] * 31 + p[i+10] * 37 + p[i+11] * 41 + p[i+12] * 43 + p[i+13] * 47 + p[i+14] * 53;
  return s;
}
/* not declared inline, two callers */
static int twocall (int x) { sink (x); sink (x + 1); sink (x + 2); return x * 7; }
/* nested: outer calls mid, mid calls leaf (all inline, all early-rejected) */
static inline int leaf (int x) { sink (x); sink (x * 2); return x ^ 9; }
static inline int mid (int x) { sink (x); return leaf (x + 1) + leaf (x + 2); }
extern char *use (char *, char *, char *);
char *f_ts (long a, long b, long c) { char x[32], y[32], z[32]; return use (mk_ts (x, a), mk_ts (y, b), mk_ts (z, c)); }
int f_huge (int *p, int n) { return huge (p, n) + huge (p + 1, n); }
int f_two (int x) { return twocall (x) + twocall (x + 1); }
int f_mid (int x) { return mid (x) + mid (gx); }
