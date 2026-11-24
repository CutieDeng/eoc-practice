
;; Function setup (setup, funcdef_no=2, decl_uid=4484, cgraph_uid=3, symbol_order=2)

int setup (struct src * s, int flag)
{
  struct ctx * c;
  int D.4495;

  c = mk ();
  if (flag != 0) goto <D.4492>; else goto <D.4493>;
  <D.4492>:
  c->tb = inv (s->fr);
  goto <D.4494>;
  <D.4493>:
  _1 = add1 (flag);
  c->tb.num = _1;
  <D.4494>:
  use (c);
  D.4495 = c->y;
  goto <D.4496>;
  <D.4496>:
  return D.4495;
}



;; Function inv (inv, funcdef_no=0, decl_uid=4476, cgraph_uid=1, symbol_order=0)

__attribute__((always_inline))
struct q inv (struct q a)
{
  struct q r;
  struct q D.4497;

  _1 = a.den;
  r.num = _1;
  _2 = a.num;
  r.den = _2;
  D.4497 = r;
  goto <D.4499>;
  <D.4499>:
  r = {CLOBBER(eos)};
  goto <D.4498>;
  <D.4498>:
  return D.4497;
}



;; Function add1 (add1, funcdef_no=1, decl_uid=4480, cgraph_uid=2, symbol_order=1)

int add1 (int v)
{
  int D.4500;

  D.4500 = v + 1;
  goto <D.4501>;
  <D.4501>:
  return D.4500;
}



;; Function only_always (only_always, funcdef_no=3, decl_uid=4488, cgraph_uid=4, symbol_order=3)

int only_always (struct src * s)
{
  struct ctx * c;
  int D.4502;

  c = mk ();
  c->tb = inv (s->fr);
  use (c);
  D.4502 = c->x;
  goto <D.4503>;
  <D.4503>:
  return D.4502;
}


