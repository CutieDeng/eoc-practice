
;; Function f1 (f1, funcdef_no=0, decl_uid=4468, cgraph_uid=1, symbol_order=0)

int f1 ()
{
  int y;
  int x;
  int D.4485;

  x = a ();
  y = b ();
  if (x <= y) goto <D.4483>; else goto <D.4484>;
  <D.4483>:
  _1 = MIN_EXPR <y, x>;
  use (_1);
  D.4485 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4486>;
  <D.4484>:
  D.4485 = 0;
  goto <D.4486>;
  <D.4486>:
  return D.4485;
}



;; Function f2 (f2, funcdef_no=1, decl_uid=4473, cgraph_uid=2, symbol_order=1)

int f2 ()
{
  int y;
  int x;
  int D.4489;

  x = a ();
  y = b ();
  if (x >= y) goto <D.4487>; else goto <D.4488>;
  <D.4487>:
  _1 = MIN_EXPR <y, x>;
  use (_1);
  D.4489 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4490>;
  <D.4488>:
  D.4489 = 0;
  goto <D.4490>;
  <D.4490>:
  return D.4489;
}



;; Function f3 (f3, funcdef_no=2, decl_uid=4478, cgraph_uid=3, symbol_order=2)

int f3 ()
{
  int y;
  int x;
  int D.4493;

  x = a ();
  y = b ();
  if (x <= y) goto <D.4491>; else goto <D.4492>;
  <D.4491>:
  _1 = MAX_EXPR <y, x>;
  use (_1);
  D.4493 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4494>;
  <D.4492>:
  D.4493 = 0;
  goto <D.4494>;
  <D.4494>:
  return D.4493;
}


