/* Early inlining of always_inline functions (inline_always_inline_functions)
   before the incremental walk: "Iterations" counts only the walk, and
   GCC 12 prints none in an always_inline function.  The callee inv is
   const, so fixup_cfg rescans the call `c->tb = inv (s->fr)', whose store
   lhs keeps its VDEF; the inlined `return r' becomes a store to the
   return variable with its own VDEF.  SRA of the inlined copies then
   clobbers the replacements, and update_ssa gives each clobbered
   register a default definition that stays in the function's table
   (never released): the SSA free list, seen in release_ssa's count.  */
struct q { int num, den; };
struct ctx { int x; struct q tb; int y; };
struct src { int z; struct q fr; };
extern struct ctx *mk (void);
extern void use (struct ctx *);

static inline __attribute__ ((always_inline)) struct q inv (struct q a)
{
  struct q r;
  r.num = a.den;
  r.den = a.num;
  return r;
}

static inline int add1 (int v)
{
  return v + 1;
}

int setup (struct src *s, int flag)
{
  struct ctx *c = mk ();
  if (flag)
    c->tb = inv (s->fr);
  else
    c->tb.num = add1 (flag);
  use (c);
  return c->y;
}

int only_always (struct src *s)
{
  struct ctx *c = mk ();
  c->tb = inv (s->fr);
  use (c);
  return c->x;
}
