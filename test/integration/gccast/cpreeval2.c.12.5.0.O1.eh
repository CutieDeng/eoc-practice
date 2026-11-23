
;; Function set_two (set_two, funcdef_no=0, decl_uid=3614, cgraph_uid=1, symbol_order=0)

void set_two (struct two * t, struct pair * p)
{
  struct two D.3616 = {.x=D.3623, .y={.a=1, .b=2}};
  struct pair D.3623;

  D.3623 = *p;
  t->x = D.3623;
  t->y.a = 1;
  t->y.b = 2;
  D.3616 = {CLOBBER(eol)};
  return;
}



;; Function swap_two (swap_two, funcdef_no=1, decl_uid=3618, cgraph_uid=2, symbol_order=1)

void swap_two (struct two * q)
{
  struct two D.3621 = {.x=D.3624, .y=D.3625};
  struct two t;
  struct pair D.3625;
  struct pair D.3624;

  t = *q;
  D.3624 = t.y;
  D.3625 = t.x;
  t.x = D.3624;
  t.y = D.3625;
  use_two (&t);
  t = {CLOBBER(eol)};
  D.3621 = {CLOBBER(eol)};
  return;
}


