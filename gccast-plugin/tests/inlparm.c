/* Inlining a callee that reassigns its parameters: setup_one_parameter
   gives every parameter a VAR_DECL copy that the PARM_DECL maps to, so
   the callee's later SSA names of L and ACC keep a declaration in the
   caller (the default definitions still become the arguments); the
   copies follow the return variable among the local declarations.  */
struct N { struct N *next; int v; };

static int
len (const struct N *l, int acc)
{
  while (l)
    {
      acc += l->v;
      l = l->next;
    }
  return acc;
}

int use (const struct N *l, int k) { return len (l, k); }
