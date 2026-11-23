
;; Function f (f, funcdef_no=0, decl_uid=3619, cgraph_uid=1, symbol_order=0)

long long int f (long long int a, int d, struct Q c)
{
  struct Q D.3621;
  long long int D.3636;

  D.3621.num = 1;
  D.3621.den = d;
  D.3636 = rescale (a, D.3621, c);
  goto <D.3638>;
  <D.3638>:
  D.3621 = {CLOBBER(eol)};
  goto <D.3637>;
  <D.3637>:
  return D.3636;
}



;; Function g (g, funcdef_no=1, decl_uid=3625, cgraph_uid=2, symbol_order=1)

long long int g (long long int a, int d, struct Q c)
{
  struct Q D.3627;
  long long int D.3639;

  D.3627.num = 1;
  D.3627.den = d;
  D.3639 = rescale_nc (a, D.3627, c);
  goto <D.3641>;
  <D.3641>:
  D.3627 = {CLOBBER(eol)};
  goto <D.3640>;
  <D.3640>:
  return D.3639;
}



;; Function scale (scale, funcdef_no=2, decl_uid=3629, cgraph_uid=3, symbol_order=2)

__attribute__((noinline))
long long int scale (struct Q b)
{
  long long int D.3642;

  _1 = b.num;
  _2 = (long long int) _1;
  _3 = _2 * 3;
  _4 = b.den;
  _5 = (long long int) _4;
  D.3642 = _3 + _5;
  goto <D.3643>;
  <D.3643>:
  return D.3642;
}



;; Function h (h, funcdef_no=3, decl_uid=3632, cgraph_uid=4, symbol_order=3)

long long int h (int d)
{
  struct Q q;
  long long int D.3644;

  q.num = 2;
  q.den = d;
  D.3644 = scale (q);
  goto <D.3646>;
  <D.3646>:
  q = {CLOBBER(eol)};
  goto <D.3645>;
  <D.3645>:
  return D.3644;
}


