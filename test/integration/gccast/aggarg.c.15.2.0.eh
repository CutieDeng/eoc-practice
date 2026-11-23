
;; Function f (f, funcdef_no=0, decl_uid=4476, cgraph_uid=1, symbol_order=0)

long long int f (long long int a, int d, struct Q c)
{
  struct Q D.4478;
  long long int D.4493;

  D.4478.num = 1;
  D.4478.den = d;
  D.4493 = rescale (a, D.4478, c);
  goto <D.4495>;
  <D.4495>:
  D.4478 = {CLOBBER(eos)};
  goto <D.4494>;
  <D.4494>:
  return D.4493;
}



;; Function g (g, funcdef_no=1, decl_uid=4482, cgraph_uid=2, symbol_order=1)

long long int g (long long int a, int d, struct Q c)
{
  struct Q D.4484;
  long long int D.4496;

  D.4484.num = 1;
  D.4484.den = d;
  D.4496 = rescale_nc (a, D.4484, c);
  goto <D.4498>;
  <D.4498>:
  D.4484 = {CLOBBER(eos)};
  goto <D.4497>;
  <D.4497>:
  return D.4496;
}



;; Function scale (scale, funcdef_no=2, decl_uid=4486, cgraph_uid=3, symbol_order=2)

__attribute__((noinline))
long long int scale (struct Q b)
{
  long long int D.4499;

  _1 = b.num;
  _2 = (long long int) _1;
  _3 = _2 * 3;
  _4 = b.den;
  _5 = (long long int) _4;
  D.4499 = _3 + _5;
  goto <D.4500>;
  <D.4500>:
  return D.4499;
}



;; Function h (h, funcdef_no=3, decl_uid=4489, cgraph_uid=4, symbol_order=3)

long long int h (int d)
{
  struct Q q;
  long long int D.4501;

  q.num = 2;
  q.den = d;
  D.4501 = scale (q);
  goto <D.4503>;
  <D.4503>:
  q = {CLOBBER(eos)};
  goto <D.4502>;
  <D.4502>:
  return D.4501;
}


