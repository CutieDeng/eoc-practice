
;; Function c1 (c1, funcdef_no=0, decl_uid=4466, cgraph_uid=1, symbol_order=0)

void c1 ()
{
  int o;
  unsigned char r;
  unsigned char b;
  unsigned char a;
  __complex__ unsigned char D.4516;

  a = 100;
  b = 200;
  _1 = (int) a;
  _2 = (int) b;
  D.4516 = .ADD_OVERFLOW (_1, _2);
  _3 = REALPART_EXPR <D.4516>;
  r = _3;
  _4 = IMAGPART_EXPR <D.4516>;
  _5 = (_Bool) _4;
  o = (int) _5;
  h (o);
  r.0_6 = r;
  _7 = (int) r.0_6;
  h (_7);
  r = {CLOBBER(eos)};
  return;
}



;; Function c2 (c2, funcdef_no=1, decl_uid=4473, cgraph_uid=2, symbol_order=1)

void c2 ()
{
  int o;
  int r;

  r = -727379968;
  o = 1;
  h (o);
  r.1_1 = r;
  h (r.1_1);
  r = {CLOBBER(eos)};
  return;
}



;; Function c3 (c3, funcdef_no=2, decl_uid=4478, cgraph_uid=3, symbol_order=2)

void c3 (int x)
{
  int o;
  int r;
  complex int D.4517;

  D.4517 = COMPLEX_EXPR <x, 0>;
  _1 = REALPART_EXPR <D.4517>;
  r = _1;
  _2 = IMAGPART_EXPR <D.4517>;
  _3 = (_Bool) _2;
  o = (int) _3;
  h (o);
  r.2_4 = r;
  h (r.2_4);
  r = {CLOBBER(eos)};
  return;
}



;; Function c4 (c4, funcdef_no=3, decl_uid=4483, cgraph_uid=4, symbol_order=3)

void c4 (int x)
{
  int o;
  int r;
  complex int D.4518;

  D.4518 = __complex__ (0, 0);
  _1 = REALPART_EXPR <D.4518>;
  r = _1;
  _2 = IMAGPART_EXPR <D.4518>;
  _3 = (_Bool) _2;
  o = (int) _3;
  h (o);
  r.3_4 = r;
  h (r.3_4);
  r = {CLOBBER(eos)};
  return;
}



;; Function c5 (c5, funcdef_no=4, decl_uid=4488, cgraph_uid=5, symbol_order=4)

void c5 (int x)
{
  int o;
  int r;
  complex int D.4519;

  D.4519 = COMPLEX_EXPR <x, 0>;
  _1 = REALPART_EXPR <D.4519>;
  r = _1;
  _2 = IMAGPART_EXPR <D.4519>;
  _3 = (_Bool) _2;
  o = (int) _3;
  h (o);
  r.4_4 = r;
  h (r.4_4);
  r = {CLOBBER(eos)};
  return;
}



;; Function c6 (c6, funcdef_no=5, decl_uid=4493, cgraph_uid=6, symbol_order=5)

void c6 (int x)
{
  int o;
  int r;
  complex int D.4520;

  D.4520 = __complex__ (0, 0);
  _1 = REALPART_EXPR <D.4520>;
  r = _1;
  _2 = IMAGPART_EXPR <D.4520>;
  _3 = (_Bool) _2;
  o = (int) _3;
  h (o);
  r.5_4 = r;
  h (r.5_4);
  r = {CLOBBER(eos)};
  return;
}



;; Function c7 (c7, funcdef_no=6, decl_uid=4498, cgraph_uid=7, symbol_order=6)

void c7 (int x)
{
  int o;
  unsigned char r;
  __complex__ unsigned char D.4521;

  D.4521 = .ADD_OVERFLOW (x, 0);
  _1 = REALPART_EXPR <D.4521>;
  r = _1;
  _2 = IMAGPART_EXPR <D.4521>;
  _3 = (_Bool) _2;
  o = (int) _3;
  h (o);
  r.6_4 = r;
  _5 = (int) r.6_4;
  h (_5);
  r = {CLOBBER(eos)};
  return;
}



;; Function k (k, funcdef_no=7, decl_uid=4503, cgraph_uid=8, symbol_order=7)

int k (int a)
{
  int r;
  int D.4525;
  complex int D.4522;

  D.4522 = .ADD_OVERFLOW (a, 2147483647);
  _1 = REALPART_EXPR <D.4522>;
  r = _1;
  _2 = IMAGPART_EXPR <D.4522>;
  _3 = (_Bool) _2;
  if (_3 != 0) goto <D.4523>; else goto <D.4524>;
  <D.4523>:
  D.4525 = -1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4527>;
  <D.4524>:
  D.4525 = r;
  goto <D.4527>;
  <D.4527>:
  r = {CLOBBER(eos)};
  goto <D.4526>;
  <D.4526>:
  return D.4525;
}



;; Function c8 (c8, funcdef_no=8, decl_uid=4507, cgraph_uid=9, symbol_order=8)

void c8 ()
{
  _1 = k (1);
  h (_1);
  _2 = k (0);
  h (_2);
  return;
}



;; Function c9 (c9, funcdef_no=9, decl_uid=4510, cgraph_uid=10, symbol_order=9)

void c9 ()
{
  int r;
  int b;
  int a;
  complex int D.4528;

  a = 7;
  b = 6;
  D.4528 = .MUL_OVERFLOW (a, b);
  _1 = REALPART_EXPR <D.4528>;
  r = _1;
  r.7_2 = r;
  h (r.7_2);
  r = {CLOBBER(eos)};
  return;
}


