/* Constructor pre-evaluation, the overlap case
   (gimplify_init_ctor_preeval_1): an aggregate element of a compound
   literal assigned by a MODIFY_EXPR that may overlap the lhs (an
   indirect reference when the lhs base is not a decl, or the lhs's own
   decl) is copied to a formal temporary before the stores.  The
   temporaries are SRA candidates and SRA is not ported, so the fixture
   stops at esra.  */
struct pair { int a, b; };
struct two { struct pair x, y; };
extern void use_two (struct two *);

void set_two (struct two *t, struct pair *p)
{
  *t = (struct two){ *p, { 1, 2 } };
}

void swap_two (struct two *q)
{
  struct two t = *q;
  t = (struct two){ t.y, t.x };
  use_two (&t);
}
