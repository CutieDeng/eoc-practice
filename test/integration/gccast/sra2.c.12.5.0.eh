
;; Function flip (flip, funcdef_no=0, decl_uid=3610, cgraph_uid=1, symbol_order=0)

struct pt flip (struct pt q)
{
  struct pt r;
  struct pt D.3635;

  _1 = q.y;
  r.x = _1;
  _2 = q.x;
  r.y = _2;
  D.3635 = r;
  goto <D.3637>;
  <D.3637>:
  r = {CLOBBER(eol)};
  goto <D.3636>;
  <D.3636>:
  return D.3635;
}



;; Function sum_param (sum_param, funcdef_no=1, decl_uid=3614, cgraph_uid=2, symbol_order=1)

int sum_param (struct pt p)
{
  int D.3638;

  _1 = p.x;
  _2 = p.x;
  _3 = _1 * _2;
  _4 = p.y;
  _5 = p.y;
  _6 = _4 * _5;
  D.3638 = _3 + _6;
  goto <D.3639>;
  <D.3639>:
  return D.3638;
}



;; Function zero_init (zero_init, funcdef_no=2, decl_uid=3617, cgraph_uid=3, symbol_order=2)

int zero_init (int a)
{
  struct pt s;
  int D.3640;

  s = {};
  s.y = a;
  _1 = s.x;
  sink (_1);
  _2 = s.x;
  _3 = s.y;
  D.3640 = _2 + _3;
  goto <D.3642>;
  <D.3642>:
  s = {CLOBBER(eol)};
  goto <D.3641>;
  <D.3641>:
  return D.3640;
}



;; Function copy_pair (copy_pair, funcdef_no=3, decl_uid=3622, cgraph_uid=4, symbol_order=3)

int copy_pair (int a, int b)
{
  struct pt v;
  struct pt u;
  int D.3643;

  u.x = a;
  u.y = b;
  _1 = u.x;
  sink (_1);
  v = u;
  _2 = v.y;
  sink (_2);
  D.3643 = v.x;
  goto <D.3645>;
  <D.3645>:
  u = {CLOBBER(eol)};
  v = {CLOBBER(eol)};
  goto <D.3644>;
  <D.3644>:
  return D.3643;
}



;; Function set_two (set_two, funcdef_no=4, decl_uid=3631, cgraph_uid=5, symbol_order=4)

void set_two (struct two * t, struct pt * p)
{
  struct two D.3633 = {.a=D.3646, .b={.x=1, .y=2}};
  struct pt D.3646;

  D.3646 = *p;
  t->a = D.3646;
  t->b.x = 1;
  t->b.y = 2;
  D.3633 = {CLOBBER(eol)};
  return;
}


