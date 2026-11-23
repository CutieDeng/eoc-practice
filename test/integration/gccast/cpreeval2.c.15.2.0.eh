
;; Function set_two (set_two, funcdef_no=0, decl_uid=4471, cgraph_uid=1, symbol_order=0)

void set_two (struct two * t, struct pair * p)
{
  struct two D.4473 = {.x=D.4480, .y={.a=1, .b=2}};
  struct pair D.4480;

  D.4480 = *p;
  t->x = D.4480;
  t->y.a = 1;
  t->y.b = 2;
  D.4473 = {CLOBBER(eos)};
  return;
}



;; Function swap_two (swap_two, funcdef_no=1, decl_uid=4475, cgraph_uid=2, symbol_order=1)

void swap_two (struct two * q)
{
  struct two D.4478 = {.x=D.4481, .y=D.4482};
  struct two t;
  struct pair D.4482;
  struct pair D.4481;

  t = *q;
  D.4481 = t.y;
  D.4482 = t.x;
  t.x = D.4481;
  t.y = D.4482;
  use_two (&t);
  t = {CLOBBER(eos)};
  D.4478 = {CLOBBER(eos)};
  return;
}


