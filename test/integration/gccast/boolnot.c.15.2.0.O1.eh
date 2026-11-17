
;; Function b1 (b1, funcdef_no=0, decl_uid=4464, cgraph_uid=1, symbol_order=0)

int b1 (_Bool b)
{
  int D.4500;

  _1 = ~b;
  if (_1 != 0) goto <D.4498>; else goto <D.4499>;
  <D.4498>:
  D.4500 = 0;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4501>;
  <D.4499>:
  D.4500 = h (3);
  goto <D.4501>;
  <D.4501>:
  return D.4500;
}



;; Function b2 (b2, funcdef_no=1, decl_uid=4467, cgraph_uid=2, symbol_order=1)

int b2 (_Bool b)
{
  int D.4502;

  _1 = ~b;
  D.4502 = (int) _1;
  goto <D.4503>;
  <D.4503>:
  return D.4502;
}



;; Function b3 (b3, funcdef_no=2, decl_uid=4470, cgraph_uid=3, symbol_order=2)

_Bool b3 (_Bool b)
{
  _Bool D.4504;

  _1 = (int) b;
  _2 = _1 != 0;
  _3 = ~_2;
  _4 = (int) _3;
  D.4504 = (_Bool) _4;
  goto <D.4505>;
  <D.4505>:
  return D.4504;
}



;; Function b4 (b4, funcdef_no=3, decl_uid=4474, cgraph_uid=4, symbol_order=3)

int b4 (_Bool b, _Bool c)
{
  int D.4508;

  _1 = ~b;
  _2 = c;
  _3 = _1 & _2;
  if (_3 != 0) goto <D.4506>; else goto <D.4507>;
  <D.4506>:
  D.4508 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4509>;
  <D.4507>:
  D.4508 = h (4);
  goto <D.4509>;
  <D.4509>:
  return D.4508;
}



;; Function b5 (b5, funcdef_no=4, decl_uid=4477, cgraph_uid=5, symbol_order=4)

int b5 (_Bool * p)
{
  int n;
  int D.4510;

  n = 0;
  goto <D.4481>;
  <D.4482>:
  n = h (n);
  <D.4481>:
  _1 = *p;
  _2 = ~_1;
  if (_2 != 0) goto <D.4482>; else goto <D.4480>;
  <D.4480>:
  D.4510 = n;
  goto <D.4511>;
  <D.4511>:
  return D.4510;
}



;; Function b6 (b6, funcdef_no=5, decl_uid=4484, cgraph_uid=6, symbol_order=5)

int b6 (int x)
{
  int D.4514;

  if (x == 0) goto <D.4512>; else goto <D.4513>;
  <D.4512>:
  D.4514 = 0;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4515>;
  <D.4513>:
  D.4514 = h (5);
  goto <D.4515>;
  <D.4515>:
  return D.4514;
}



;; Function b7 (b7, funcdef_no=6, decl_uid=4487, cgraph_uid=7, symbol_order=6)

int b7 (unsigned char c)
{
  int D.4518;

  if (c == 0) goto <D.4516>; else goto <D.4517>;
  <D.4516>:
  D.4518 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4519>;
  <D.4517>:
  _1 = (int) c;
  D.4518 = h (_1);
  goto <D.4519>;
  <D.4519>:
  return D.4518;
}



;; Function b8 (b8, funcdef_no=7, decl_uid=4490, cgraph_uid=8, symbol_order=7)

int b8 (unsigned int x)
{
  unsigned int y;
  int D.4522;

  y = ~x;
  if (y <= 4) goto <D.4520>; else goto <D.4521>;
  <D.4520>:
  D.4522 = h (1);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4523>;
  <D.4521>:
  D.4522 = 0;
  goto <D.4523>;
  <D.4523>:
  return D.4522;
}



;; Function b9 (b9, funcdef_no=8, decl_uid=4494, cgraph_uid=9, symbol_order=8)

int b9 (unsigned int u)
{
  int s;
  int D.4526;

  s = (int) u;
  if (s == 7) goto <D.4524>; else goto <D.4525>;
  <D.4524>:
  D.4526 = h (2);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4527>;
  <D.4525>:
  D.4526 = 0;
  goto <D.4527>;
  <D.4527>:
  return D.4526;
}


