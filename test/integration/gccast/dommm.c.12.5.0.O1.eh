
;; Function f1 (f1, funcdef_no=0, decl_uid=3611, cgraph_uid=1, symbol_order=0)

int f1 ()
{
  int y;
  int x;
  int D.3628;

  x = a ();
  y = b ();
  if (x <= y) goto <D.3626>; else goto <D.3627>;
  <D.3626>:
  _1 = MIN_EXPR <y, x>;
  use (_1);
  D.3628 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3629>;
  <D.3627>:
  D.3628 = 0;
  goto <D.3629>;
  <D.3629>:
  return D.3628;
}



;; Function f2 (f2, funcdef_no=1, decl_uid=3616, cgraph_uid=2, symbol_order=1)

int f2 ()
{
  int y;
  int x;
  int D.3632;

  x = a ();
  y = b ();
  if (x >= y) goto <D.3630>; else goto <D.3631>;
  <D.3630>:
  _1 = MIN_EXPR <y, x>;
  use (_1);
  D.3632 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3633>;
  <D.3631>:
  D.3632 = 0;
  goto <D.3633>;
  <D.3633>:
  return D.3632;
}



;; Function f3 (f3, funcdef_no=2, decl_uid=3621, cgraph_uid=3, symbol_order=2)

int f3 ()
{
  int y;
  int x;
  int D.3636;

  x = a ();
  y = b ();
  if (x <= y) goto <D.3634>; else goto <D.3635>;
  <D.3634>:
  _1 = MAX_EXPR <y, x>;
  use (_1);
  D.3636 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3637>;
  <D.3635>:
  D.3636 = 0;
  goto <D.3637>;
  <D.3637>:
  return D.3636;
}


