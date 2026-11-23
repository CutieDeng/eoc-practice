/* Constructor pre-evaluation (gimplify_init_ctor_preeval): a compound
   literal assigned by a MODIFY_EXPR (not an INIT_EXPR) has its elements
   gimplified before the stores, in place, so the literal's DECL_INITIAL
   (printed with its declaration) shows the temporaries, and a cleared
   constructor prints as {} (the overlap case is in cpreeval2.c).  The
   literal's dead clobber is removed by remove_unused_locals through
   unlink_stmt_vdef, which moves only the virtual operands: the later uses
   of the parameter keep their immediate-use order (modref1 lists them).
   pick_rate: ch2 copies the loop header with i = 0, and do_rpo_vn over
   the copy takes the SSA name value of rates + 0 (eliminate_stmt removes
   the statement and its uses take the name).  */
struct pair { int a, b; };
struct quad { int a, b, c, d; };
struct ctx { int rate; int flags; struct pair tb; struct quad q; };

void set_tb (struct ctx *c, int k)
{
  {
    c->tb = (struct pair){ 1, c->rate };
  }
  if (k)
    c->flags |= 4;
}

void set_q (struct ctx *c, int v)
{
  c->q = (struct quad){ .b = v };
}

void pick_rate (struct ctx *c, const int *const *rates)
{
  if (*rates)
    {
      c->rate = (*rates)[0];
      for (int i = 0; (*rates)[i]; i++)
        if ((*rates)[i] == 44100)
          c->rate = 44100;
    }
}
