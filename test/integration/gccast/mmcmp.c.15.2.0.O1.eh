
;; Function c1 (c1, funcdef_no=0, decl_uid=4466, cgraph_uid=1, symbol_order=0)

int c1 ()
{
  int m;
  int x;
  int D.4500;

  x = get ();
  m = MIN_EXPR <x, 0>;
  use (m);
  if (m < 0) goto <D.4498>; else goto <D.4499>;
  <D.4498>:
  D.4500 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4501>;
  <D.4499>:
  D.4500 = 0;
  goto <D.4501>;
  <D.4501>:
  return D.4500;
}



;; Function a1 (a1, funcdef_no=1, decl_uid=4471, cgraph_uid=2, symbol_order=1)

int a1 ()
{
  _Bool b;
  int m;
  int x;
  int D.4502;

  x = get ();
  m = MIN_EXPR <x, 0>;
  use (m);
  b = m < 0;
  D.4502 = (int) b;
  goto <D.4503>;
  <D.4503>:
  return D.4502;
}



;; Function c2 (c2, funcdef_no=2, decl_uid=4477, cgraph_uid=3, symbol_order=2)

int c2 ()
{
  int m;
  int x;
  int D.4506;

  x = get ();
  m = MAX_EXPR <x, 5>;
  use (m);
  if (m > 3) goto <D.4504>; else goto <D.4505>;
  <D.4504>:
  D.4506 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4507>;
  <D.4505>:
  D.4506 = 0;
  goto <D.4507>;
  <D.4507>:
  return D.4506;
}



;; Function c3 (c3, funcdef_no=3, decl_uid=4482, cgraph_uid=4, symbol_order=3)

int c3 ()
{
  int m;
  int x;
  int D.4510;

  x = get ();
  m = MIN_EXPR <x, 7>;
  use (m);
  if (m <= 3) goto <D.4508>; else goto <D.4509>;
  <D.4508>:
  D.4510 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4511>;
  <D.4509>:
  D.4510 = 0;
  goto <D.4511>;
  <D.4511>:
  return D.4510;
}



;; Function eq (eq, funcdef_no=4, decl_uid=4487, cgraph_uid=5, symbol_order=4)

int eq ()
{
  int m;
  int x;
  int D.4514;

  x = get ();
  m = MIN_EXPR <x, 5>;
  use (m);
  if (m == 7) goto <D.4512>; else goto <D.4513>;
  <D.4512>:
  D.4514 = 3;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4517>;
  <D.4513>:
  if (m == 2) goto <D.4515>; else goto <D.4516>;
  <D.4515>:
  D.4514 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4517>;
  <D.4516>:
  D.4514 = 0;
  goto <D.4517>;
  <D.4517>:
  return D.4514;
}



;; Function d (d, funcdef_no=5, decl_uid=4492, cgraph_uid=6, symbol_order=5)

int d ()
{
  int m;
  int y;
  int x;
  int D.4520;

  x = get ();
  y = get ();
  m = MIN_EXPR <y, x>;
  use (m);
  if (x >= m) goto <D.4518>; else goto <D.4519>;
  <D.4518>:
  D.4520 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4521>;
  <D.4519>:
  D.4520 = 0;
  goto <D.4521>;
  <D.4521>:
  return D.4520;
}


