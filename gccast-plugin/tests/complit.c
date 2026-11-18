/* Compound literals (gimplify_compound_literal_expr): an array literal
   whose address is passed (the FFmpeg av_err2str idiom: an incomplete
   constructor clears the object, `D = {}'), a struct literal copied into
   a variable (gimplify_modify_expr_rhs takes its initializer), struct
   literals passed by address, a scalar literal used as an rvalue (its
   initializer is substituted and the unused declaration still prints it),
   and one in a loop.  The struct temporaries escape, so SRA (not ported)
   leaves them alone.  */
extern char *fmt_err (char *buf, unsigned long size, int err);
struct pair { int a, b; };
extern int use_pp (const struct pair *, const struct pair *);

const char *err_text (int err)
{
  return fmt_err ((char[64]){0}, 64, err);
}

int sum_pair (int x)
{
  struct pair p = (struct pair){ x, x + 1 };
  return use_pp (&p, 0);
}

int scalar_lit (int x)
{
  return x + (int){ 3 };
}

int pair_call (int x)
{
  return use_pp (&(struct pair){ x, 2 }, &(struct pair){ 0 });
}

long loop_lit (int n)
{
  long t = 0;
  for (int i = 0; i < n; i++)
    t += fmt_err ((char[16]){0}, 16, i)[0];
  return t;
}
