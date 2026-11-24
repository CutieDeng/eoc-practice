
;; Function f (f, funcdef_no=3, decl_uid=4478, cgraph_uid=4, symbol_order=3)

int f (int v)
{
  struct pair s;
  int D.4482;

  set_a (&s, v);
  _1 = addk (v, 5);
  s.b = _1;
  use (&s);
  D.4482 = get_b (&s);
  goto <D.4484>;
  <D.4484>:
  s = {CLOBBER(eos)};
  goto <D.4483>;
  <D.4483>:
  return D.4482;
}



;; Function set_a (set_a, funcdef_no=1, decl_uid=4471, cgraph_uid=2, symbol_order=1)

void set_a (struct pair * p, int v)
{
  p->a = v;
  return;
}



;; Function addk (addk, funcdef_no=2, decl_uid=4475, cgraph_uid=3, symbol_order=2)

int addk (int x, int k)
{
  int D.4485;

  D.4485 = k + x;
  goto <D.4486>;
  <D.4486>:
  return D.4485;
}



;; Function get_b (get_b, funcdef_no=0, decl_uid=4467, cgraph_uid=1, symbol_order=0)

int get_b (const struct pair * p)
{
  int D.4487;

  D.4487 = p->b;
  goto <D.4488>;
  <D.4488>:
  return D.4487;
}


