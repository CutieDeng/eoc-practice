
;; Function c1 (c1, funcdef_no=0, decl_uid=3609, cgraph_uid=1, symbol_order=0)

void c1 ()
{
  int o;
  unsigned char r;
  unsigned char b;
  unsigned char a;
  __complex__ unsigned char D.3659;

  a = 100;
  b = 200;
  _1 = (int) a;
  _2 = (int) b;
  D.3659 = .ADD_OVERFLOW (_1, _2);
  _3 = REALPART_EXPR <D.3659>;
  r = _3;
  _4 = IMAGPART_EXPR <D.3659>;
  _5 = (_Bool) _4;
  o = (int) _5;
  h (o);
  r.0_6 = r;
  _7 = (int) r.0_6;
  h (_7);
  r = {CLOBBER(eol)};
  return;
}



;; Function c2 (c2, funcdef_no=1, decl_uid=3616, cgraph_uid=2, symbol_order=1)

void c2 ()
{
  int o;
  int r;

  r = -727379968;
  o = 1;
  h (o);
  r.1_1 = r;
  h (r.1_1);
  r = {CLOBBER(eol)};
  return;
}



;; Function c3 (c3, funcdef_no=2, decl_uid=3621, cgraph_uid=3, symbol_order=2)

void c3 (int x)
{
  int o;
  int r;
  complex int D.3660;

  D.3660 = COMPLEX_EXPR <x, 0>;
  _1 = REALPART_EXPR <D.3660>;
  r = _1;
  _2 = IMAGPART_EXPR <D.3660>;
  _3 = (_Bool) _2;
  o = (int) _3;
  h (o);
  r.2_4 = r;
  h (r.2_4);
  r = {CLOBBER(eol)};
  return;
}



;; Function c4 (c4, funcdef_no=3, decl_uid=3626, cgraph_uid=4, symbol_order=3)

void c4 (int x)
{
  int o;
  int r;
  complex int D.3661;

  D.3661 = __complex__ (0, 0);
  _1 = REALPART_EXPR <D.3661>;
  r = _1;
  _2 = IMAGPART_EXPR <D.3661>;
  _3 = (_Bool) _2;
  o = (int) _3;
  h (o);
  r.3_4 = r;
  h (r.3_4);
  r = {CLOBBER(eol)};
  return;
}



;; Function c5 (c5, funcdef_no=4, decl_uid=3631, cgraph_uid=5, symbol_order=4)

void c5 (int x)
{
  int o;
  int r;
  complex int D.3662;

  D.3662 = COMPLEX_EXPR <x, 0>;
  _1 = REALPART_EXPR <D.3662>;
  r = _1;
  _2 = IMAGPART_EXPR <D.3662>;
  _3 = (_Bool) _2;
  o = (int) _3;
  h (o);
  r.4_4 = r;
  h (r.4_4);
  r = {CLOBBER(eol)};
  return;
}



;; Function c6 (c6, funcdef_no=5, decl_uid=3636, cgraph_uid=6, symbol_order=5)

void c6 (int x)
{
  int o;
  int r;
  complex int D.3663;

  D.3663 = __complex__ (0, 0);
  _1 = REALPART_EXPR <D.3663>;
  r = _1;
  _2 = IMAGPART_EXPR <D.3663>;
  _3 = (_Bool) _2;
  o = (int) _3;
  h (o);
  r.5_4 = r;
  h (r.5_4);
  r = {CLOBBER(eol)};
  return;
}



;; Function c7 (c7, funcdef_no=6, decl_uid=3641, cgraph_uid=7, symbol_order=6)

void c7 (int x)
{
  int o;
  unsigned char r;
  __complex__ unsigned char D.3664;

  D.3664 = .ADD_OVERFLOW (x, 0);
  _1 = REALPART_EXPR <D.3664>;
  r = _1;
  _2 = IMAGPART_EXPR <D.3664>;
  _3 = (_Bool) _2;
  o = (int) _3;
  h (o);
  r.6_4 = r;
  _5 = (int) r.6_4;
  h (_5);
  r = {CLOBBER(eol)};
  return;
}



;; Function k (k, funcdef_no=7, decl_uid=3646, cgraph_uid=8, symbol_order=7)

int k (int a)
{
  int r;
  int D.3668;
  complex int D.3665;

  D.3665 = .ADD_OVERFLOW (a, 2147483647);
  _1 = REALPART_EXPR <D.3665>;
  r = _1;
  _2 = IMAGPART_EXPR <D.3665>;
  _3 = (_Bool) _2;
  if (_3 != 0) goto <D.3666>; else goto <D.3667>;
  <D.3666>:
  D.3668 = -1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3670>;
  <D.3667>:
  D.3668 = r;
  goto <D.3670>;
  <D.3670>:
  r = {CLOBBER(eol)};
  goto <D.3669>;
  <D.3669>:
  return D.3668;
}



;; Function c8 (c8, funcdef_no=8, decl_uid=3650, cgraph_uid=9, symbol_order=8)

void c8 ()
{
  _1 = k (1);
  h (_1);
  _2 = k (0);
  h (_2);
  return;
}



;; Function c9 (c9, funcdef_no=9, decl_uid=3653, cgraph_uid=10, symbol_order=9)

void c9 ()
{
  int r;
  int b;
  int a;
  complex int D.3671;

  a = 7;
  b = 6;
  D.3671 = .MUL_OVERFLOW (a, b);
  _1 = REALPART_EXPR <D.3671>;
  r = _1;
  r.7_2 = r;
  h (r.7_2);
  r = {CLOBBER(eol)};
  return;
}


