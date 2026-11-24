/* Early inlining folds every copied statement (fold_marked_statements ->
   fold_stmt): a pointer parameter replaced by &local turns p->f into
   MEM[(T *)&local].f, which maybe_canonicalize_mem_ref_addr rewrites to
   local.f (also through a const-qualified pointer); a constant argument
   that lands first in a commutative operation is put second.  */
struct pair { int a; int b; };
extern void use (struct pair *);

static inline int get_b (const struct pair *p)
{
  return p->b;
}

static inline void set_a (struct pair *p, int v)
{
  p->a = v;
}

static inline int addk (int x, int k)
{
  return k + x;
}

int f (int v)
{
  struct pair s;
  set_a (&s, v);
  s.b = addk (v, 5);
  use (&s);
  return get_b (&s);
}
