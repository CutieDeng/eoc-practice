
;; Function h1 (h1, funcdef_no=0, decl_uid=4462, cgraph_uid=1, symbol_order=0)

int h1 ()
{
  double d;
  int D.4512;

  d = 2.75e+0;
  D.4512 = (int) d;
  goto <D.4513>;
  <D.4513>:
  return D.4512;
}



;; Function h2 (h2, funcdef_no=1, decl_uid=4466, cgraph_uid=2, symbol_order=1)

int h2 ()
{
  double d;
  int D.4514;

  d = -1.000000000000000019884624838656e+30;
  D.4514 = (int) d;
  goto <D.4515>;
  <D.4515>:
  return D.4514;
}



;; Function h3 (h3, funcdef_no=2, decl_uid=4470, cgraph_uid=3, symbol_order=2)

double h3 ()
{
  int i;
  double D.4516;

  i = 7;
  D.4516 = (double) i;
  goto <D.4517>;
  <D.4517>:
  return D.4516;
}



;; Function h4 (h4, funcdef_no=3, decl_uid=4474, cgraph_uid=4, symbol_order=3)

float h4 ()
{
  int i;
  float D.4518;

  i = 16777217;
  D.4518 = (float) i;
  goto <D.4519>;
  <D.4519>:
  return D.4518;
}



;; Function h5 (h5, funcdef_no=4, decl_uid=4478, cgraph_uid=5, symbol_order=4)

float h5 ()
{
  double d;
  float D.4520;

  d = 1.000000000000000055511151231257827021181583404541015625e-1;
  D.4520 = (float) d;
  goto <D.4521>;
  <D.4521>:
  return D.4520;
}



;; Function h6 (h6, funcdef_no=5, decl_uid=4482, cgraph_uid=6, symbol_order=5)

double h6 ()
{
  float f;
  double D.4522;

  f = 1.00000001490116119384765625e-1;
  D.4522 = (double) f;
  goto <D.4523>;
  <D.4523>:
  return D.4522;
}



;; Function h7 (h7, funcdef_no=6, decl_uid=4486, cgraph_uid=7, symbol_order=6)

double h7 (double x)
{
  double c;
  double D.4524;

  c = 2.0e+0;
  D.4524 = __builtin_copysign (x, c);
  goto <D.4525>;
  <D.4525>:
  return D.4524;
}



;; Function h8 (h8, funcdef_no=7, decl_uid=4490, cgraph_uid=8, symbol_order=7)

double h8 (double x)
{
  double c;
  double D.4526;

  c = -0.0;
  D.4526 = __builtin_copysign (x, c);
  goto <D.4527>;
  <D.4527>:
  return D.4526;
}



;; Function h9 (h9, funcdef_no=8, decl_uid=4497, cgraph_uid=9, symbol_order=8)

void h9 (struct S * p)
{
  struct S s;

  s.a = 0.0;
  s.b = 0.0;
  *p = s;
  s = {CLOBBER(eos)};
  return;
}



;; Function h10 (h10, funcdef_no=9, decl_uid=4501, cgraph_uid=10, symbol_order=9)

void h10 (struct S * p)
{
  struct S s;

  s.a = -0.0;
  s.b = 0.0;
  *p = s;
  s = {CLOBBER(eos)};
  return;
}



;; Function h11 (h11, funcdef_no=10, decl_uid=4505, cgraph_uid=11, symbol_order=10)

int h11 (double x)
{
  int D.4528;

  _1 = x > -2.0e+0;
  D.4528 = (int) _1;
  goto <D.4529>;
  <D.4529>:
  return D.4528;
}



;; Function h12 (h12, funcdef_no=11, decl_uid=4508, cgraph_uid=12, symbol_order=11)

unsigned int h12 ()
{
  double d;
  unsigned int D.4530;

  d = 3.0e+9;
  D.4530 = (unsigned int) d;
  goto <D.4531>;
  <D.4531>:
  return D.4530;
}


