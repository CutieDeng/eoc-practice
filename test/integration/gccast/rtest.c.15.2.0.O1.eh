
;; Function f1 (f1, funcdef_no=0, decl_uid=4466, cgraph_uid=1, symbol_order=0)

int f1 (char * s)
{
  char c;
  int D.4506;

  c = *s;
  _1 = c == 45;
  _2 = c == 47;
  _3 = _1 | _2;
  D.4506 = (int) _3;
  goto <D.4507>;
  <D.4507>:
  return D.4506;
}



;; Function f2 (f2, funcdef_no=1, decl_uid=4470, cgraph_uid=2, symbol_order=1)

int f2 (int x)
{
  int D.4508;

  _1 = x == 43;
  _2 = x == 75;
  _3 = _1 | _2;
  D.4508 = (int) _3;
  goto <D.4509>;
  <D.4509>:
  return D.4508;
}



;; Function f3 (f3, funcdef_no=2, decl_uid=4473, cgraph_uid=3, symbol_order=2)

int f3 (int x)
{
  int D.4510;

  x.0_1 = (unsigned int) x;
  _2 = x.0_1 + 4294967294;
  _3 = _2 <= 3;
  D.4510 = (int) _3;
  goto <D.4511>;
  <D.4511>:
  return D.4510;
}



;; Function f4 (f4, funcdef_no=3, decl_uid=4476, cgraph_uid=4, symbol_order=3)

void f4 ()
{
  VID.1_1 = VID;
  if (VID.1_1 == 0) goto <D.4512>; else goto <D.4513>;
  <D.4512>:
  PID.2_2 = PID;
  if (PID.2_2 == 0) goto <D.4514>; else goto <D.4515>;
  <D.4514>:
  VID = 1;
  PID = 2;
  <D.4515>:
  <D.4513>:
  return;
}



;; Function f5 (f5, funcdef_no=4, decl_uid=4479, cgraph_uid=5, symbol_order=4)

int f5 (int x)
{
  int D.4518;

  x.3_1 = (unsigned int) x;
  _2 = x.3_1 + 4294967293;
  if (_2 <= 1) goto <D.4516>; else goto <D.4517>;
  <D.4516>:
  D.4518 = g (x);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4519>;
  <D.4517>:
  D.4518 = 0;
  goto <D.4519>;
  <D.4519>:
  return D.4518;
}



;; Function f7 (f7, funcdef_no=5, decl_uid=4483, cgraph_uid=6, symbol_order=5)

int f7 (unsigned int x, unsigned int y)
{
  int D.4522;

  _1 = x <= 7;
  _2 = y <= 7;
  _3 = _1 & _2;
  if (_3 != 0) goto <D.4520>; else goto <D.4521>;
  <D.4520>:
  D.4522 = g (2);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4523>;
  <D.4521>:
  D.4522 = 0;
  goto <D.4523>;
  <D.4523>:
  return D.4522;
}



;; Function f8 (f8, funcdef_no=6, decl_uid=4487, cgraph_uid=7, symbol_order=6)

int f8 (int x, int y)
{
  int D.4526;

  _1 = x < 0;
  _2 = y < 0;
  _3 = _1 & _2;
  if (_3 != 0) goto <D.4524>; else goto <D.4525>;
  <D.4524>:
  D.4526 = g (3);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4527>;
  <D.4525>:
  D.4526 = 0;
  goto <D.4527>;
  <D.4527>:
  return D.4526;
}



;; Function f9 (f9, funcdef_no=7, decl_uid=4491, cgraph_uid=8, symbol_order=7)

int f9 (int x, short int y)
{
  int D.4530;

  _1 = x == 0;
  _2 = y == 0;
  _3 = _1 & _2;
  if (_3 != 0) goto <D.4528>; else goto <D.4529>;
  <D.4528>:
  D.4530 = g (4);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4531>;
  <D.4529>:
  D.4530 = 0;
  goto <D.4531>;
  <D.4531>:
  return D.4530;
}



;; Function f6 (f6, funcdef_no=8, decl_uid=4495, cgraph_uid=9, symbol_order=8)

int f6 (int x, int y)
{
  int D.4534;

  _1 = x == -1;
  _2 = y == -1;
  _3 = _1 & _2;
  if (_3 != 0) goto <D.4532>; else goto <D.4533>;
  <D.4532>:
  D.4534 = g (1);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4535>;
  <D.4533>:
  D.4534 = 0;
  goto <D.4535>;
  <D.4535>:
  return D.4534;
}



;; Function f10 (f10, funcdef_no=9, decl_uid=4499, cgraph_uid=10, symbol_order=9)

int f10 (int x, unsigned int y)
{
  int D.4536;

  y.4_1 = (int) y;
  _2 = x | y.4_1;
  _3 = _2 != 0;
  D.4536 = (int) _3;
  goto <D.4537>;
  <D.4537>:
  return D.4536;
}



;; Function f11 (f11, funcdef_no=10, decl_uid=4503, cgraph_uid=11, symbol_order=10)

int f11 (int x, int y)
{
  int D.4540;

  _1 = x | y;
  if (_1 == 0) goto <D.4538>; else goto <D.4539>;
  <D.4538>:
  D.4540 = g (5);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4541>;
  <D.4539>:
  D.4540 = 0;
  goto <D.4541>;
  <D.4541>:
  return D.4540;
}


