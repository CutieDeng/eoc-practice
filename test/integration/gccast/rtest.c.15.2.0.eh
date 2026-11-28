
;; Function f1 (f1, funcdef_no=0, decl_uid=4466, cgraph_uid=1, symbol_order=0)

int f1 (char * s)
{
  char c;
  int D.4494;

  c = *s;
  _1 = c == 45;
  _2 = c == 47;
  _3 = _1 | _2;
  D.4494 = (int) _3;
  goto <D.4495>;
  <D.4495>:
  return D.4494;
}



;; Function f2 (f2, funcdef_no=1, decl_uid=4470, cgraph_uid=2, symbol_order=1)

int f2 (int x)
{
  int D.4496;

  _1 = x == 43;
  _2 = x == 75;
  _3 = _1 | _2;
  D.4496 = (int) _3;
  goto <D.4497>;
  <D.4497>:
  return D.4496;
}



;; Function f3 (f3, funcdef_no=2, decl_uid=4473, cgraph_uid=3, symbol_order=2)

int f3 (int x)
{
  int D.4498;

  _1 = x > 1;
  _2 = x <= 5;
  _3 = _1 & _2;
  D.4498 = (int) _3;
  goto <D.4499>;
  <D.4499>:
  return D.4498;
}



;; Function f4 (f4, funcdef_no=3, decl_uid=4476, cgraph_uid=4, symbol_order=3)

void f4 ()
{
  VID.0_1 = VID;
  if (VID.0_1 == 0) goto <D.4500>; else goto <D.4501>;
  <D.4500>:
  PID.1_2 = PID;
  if (PID.1_2 == 0) goto <D.4502>; else goto <D.4503>;
  <D.4502>:
  VID = 1;
  PID = 2;
  <D.4503>:
  <D.4501>:
  return;
}



;; Function f5 (f5, funcdef_no=4, decl_uid=4479, cgraph_uid=5, symbol_order=4)

int f5 (int x)
{
  int D.4507;

  if (x == 3) goto <D.4504>; else goto <D.4506>;
  <D.4506>:
  if (x == 4) goto <D.4504>; else goto <D.4505>;
  <D.4504>:
  D.4507 = g (x);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4508>;
  <D.4505>:
  D.4507 = 0;
  goto <D.4508>;
  <D.4508>:
  return D.4507;
}



;; Function f7 (f7, funcdef_no=5, decl_uid=4483, cgraph_uid=6, symbol_order=5)

int f7 (unsigned int x, unsigned int y)
{
  int D.4513;

  if (x <= 7) goto <D.4509>; else goto <D.4510>;
  <D.4509>:
  if (y <= 7) goto <D.4511>; else goto <D.4512>;
  <D.4511>:
  D.4513 = g (2);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4514>;
  <D.4512>:
  <D.4510>:
  D.4513 = 0;
  goto <D.4514>;
  <D.4514>:
  return D.4513;
}



;; Function f8 (f8, funcdef_no=6, decl_uid=4487, cgraph_uid=7, symbol_order=6)

int f8 (int x, int y)
{
  int D.4519;

  if (x < 0) goto <D.4515>; else goto <D.4516>;
  <D.4515>:
  if (y < 0) goto <D.4517>; else goto <D.4518>;
  <D.4517>:
  D.4519 = g (3);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4520>;
  <D.4518>:
  <D.4516>:
  D.4519 = 0;
  goto <D.4520>;
  <D.4520>:
  return D.4519;
}



;; Function f9 (f9, funcdef_no=7, decl_uid=4491, cgraph_uid=8, symbol_order=7)

int f9 (int x, short int y)
{
  int D.4525;

  if (x == 0) goto <D.4521>; else goto <D.4522>;
  <D.4521>:
  if (y == 0) goto <D.4523>; else goto <D.4524>;
  <D.4523>:
  D.4525 = g (4);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4526>;
  <D.4524>:
  <D.4522>:
  D.4525 = 0;
  goto <D.4526>;
  <D.4526>:
  return D.4525;
}


