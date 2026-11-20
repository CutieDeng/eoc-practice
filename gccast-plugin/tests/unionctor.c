/* categorize_ctor_elements on unions (expr.cc complete_ctor_at_level_p,
   15.2's padding rules): 12.5 takes a union element as complete when
   the initialized member's type has the union's size, 15.2 takes one
   element as complete (a smaller member: padding, -1) and no element as
   incomplete when the union has fields.  A complete constant compound
   literal is dropped to the constant pool (*lCN), an incomplete one is
   cleared and its nested constructors stored element-wise
   (gimplify_init_ctor_eval).  Inlining keeps a callee's default
   definition of an uninitialized local a default definition.  The
   cleared objects keep live bytes at both ends (DSE's trimming is not
   ported) */
extern int copy (void *, const void *);
extern void use (void *);

struct L { int order; int nb; union { unsigned long mask; void *map; } u; void *opaque; };
struct S { long z0; union { char c; long l; } u; long z1; };
struct D { int k; union { char c; int i; } u; };
struct E { union { int i; float f; } u; int a; union { int i; float f; } v; };

int c_full (struct L *dst)
{
  return copy (dst, &(struct L){ 1, 2, { 3 }, 0 });
}

int c_small (struct S *dst)
{
  return copy (dst, &(struct S){ 0, { 'x' }, 0 });
}

int c_dimode (struct D *dst)
{
  return copy (dst, &(struct D){ 0, { 'y' } });
}

int c_empty (struct E *dst)
{
  return copy (dst, &(struct E){ {}, 5, {} });
}

void c_local (void)
{
  struct L l = { 5, 6, { 7 }, 0 };
  use (&l);
}

static int pick (const struct L *codec, struct L *dst)
{
  const struct L *p, *best;
  int nb = 0;
  if (!codec)
    return copy (dst, &(struct L){ 1, 2, { 3 }, 0 });
  p = codec;
  while (p->nb)
    {
      if (p->nb > nb)
        {
          best = p;
          nb = p->nb;
        }
      p++;
    }
  return copy (dst, best);
}

int caller (const struct L *const *codecs, struct L *dst, int n)
{
  int r = 0;
  for (int i = 0; i < n; i++)
    r += pick (codecs[i], dst);
  return r;
}
