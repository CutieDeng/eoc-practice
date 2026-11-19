/* Patterns of FFmpeg's remux.c: three early-inlined copies of a helper
   whose memory call reads through the caller's pointer (update_ssa
   renames only their virtual operands, so the pointer's uses keep the
   copy order: modref visits them first copy first); a loop whose copied
   header compares (unsigned) i with i = 0 (ch2's region VN folds the
   conversion); the address of a field at a non-zero offset (non-NULL in
   range_of_address).  */
struct tb { int num, den; };
struct ctx { int pad; unsigned nb; void *pb; };
extern char *fmt2 (char *, long, struct tb);
extern void out (const char *, char *, char *, char *);
extern int open_io (void **);
extern void sink (void *);
extern struct ctx *gctx;

static inline char *fmt1 (char *buf, long ts, const struct tb *tb)
{
  return fmt2 (buf, ts, *tb);
}

void logp (const struct tb *t, long a, long b, long c)
{
  char x[32], y[32], z[32];
  out ("x", fmt1 (x, a, t), fmt1 (y, b, t), fmt1 (z, c, t));
}

int loop_nb (struct ctx *c, int *m)
{
  int s = 0;
  for (int i = 0; i < c->nb; i++)
    s += m[i];
  return s;
}

int open_pb (int flag)
{
  struct ctx *c = gctx;
  void **p = &c->pb;
  if (flag)
    sink (p);
  return open_io (p);
}
