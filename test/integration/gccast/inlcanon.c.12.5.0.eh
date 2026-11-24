
;; Function f (f, funcdef_no=3, decl_uid=3621, cgraph_uid=4, symbol_order=3)

int f (int v)
{
  struct pair s;
  int D.3625;

  set_a (&s, v);
  _1 = addk (v, 5);
  s.b = _1;
  use (&s);
  D.3625 = get_b (&s);
  goto <D.3627>;
  <D.3627>:
  s = {CLOBBER(eol)};
  goto <D.3626>;
  <D.3626>:
  return D.3625;
}



;; Function set_a (set_a, funcdef_no=1, decl_uid=3614, cgraph_uid=2, symbol_order=1)

void set_a (struct pair * p, int v)
{
  p->a = v;
  return;
}



;; Function addk (addk, funcdef_no=2, decl_uid=3618, cgraph_uid=3, symbol_order=2)

int addk (int x, int k)
{
  int D.3628;

  D.3628 = k + x;
  goto <D.3629>;
  <D.3629>:
  return D.3628;
}



;; Function get_b (get_b, funcdef_no=0, decl_uid=3610, cgraph_uid=1, symbol_order=0)

int get_b (const struct pair * p)
{
  int D.3630;

  D.3630 = p->b;
  goto <D.3631>;
  <D.3631>:
  return D.3630;
}


