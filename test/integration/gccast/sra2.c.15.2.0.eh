
;; Function flip (flip, funcdef_no=0, decl_uid=4467, cgraph_uid=1, symbol_order=0)

struct pt flip (struct pt q)
{
  struct pt r;
  struct pt D.4492;

  _1 = q.y;
  r.x = _1;
  _2 = q.x;
  r.y = _2;
  D.4492 = r;
  goto <D.4494>;
  <D.4494>:
  r = {CLOBBER(eos)};
  goto <D.4493>;
  <D.4493>:
  return D.4492;
}



;; Function sum_param (sum_param, funcdef_no=1, decl_uid=4471, cgraph_uid=2, symbol_order=1)

int sum_param (struct pt p)
{
  int D.4495;

  _1 = p.x;
  _2 = p.x;
  _3 = _1 * _2;
  _4 = p.y;
  _5 = p.y;
  _6 = _4 * _5;
  D.4495 = _3 + _6;
  goto <D.4496>;
  <D.4496>:
  return D.4495;
}



;; Function zero_init (zero_init, funcdef_no=2, decl_uid=4474, cgraph_uid=3, symbol_order=2)

int zero_init (int a)
{
  struct pt s;
  int D.4497;

  s = {};
  s.y = a;
  _1 = s.x;
  sink (_1);
  _2 = s.x;
  _3 = s.y;
  D.4497 = _2 + _3;
  goto <D.4499>;
  <D.4499>:
  s = {CLOBBER(eos)};
  goto <D.4498>;
  <D.4498>:
  return D.4497;
}



;; Function copy_pair (copy_pair, funcdef_no=3, decl_uid=4479, cgraph_uid=4, symbol_order=3)

int copy_pair (int a, int b)
{
  struct pt v;
  struct pt u;
  int D.4500;

  u.x = a;
  u.y = b;
  _1 = u.x;
  sink (_1);
  v = u;
  _2 = v.y;
  sink (_2);
  D.4500 = v.x;
  goto <D.4502>;
  <D.4502>:
  u = {CLOBBER(eos)};
  v = {CLOBBER(eos)};
  goto <D.4501>;
  <D.4501>:
  return D.4500;
}



;; Function set_two (set_two, funcdef_no=4, decl_uid=4488, cgraph_uid=5, symbol_order=4)

void set_two (struct two * t, struct pt * p)
{
  struct two D.4490 = {.a=D.4503, .b={.x=1, .y=2}};
  struct pt D.4503;

  D.4503 = *p;
  t->a = D.4503;
  t->b.x = 1;
  t->b.y = 2;
  D.4490 = {CLOBBER(eos)};
  return;
}


