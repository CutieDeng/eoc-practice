
;; Function lo (lo, funcdef_no=0, decl_uid=3609, cgraph_uid=1, symbol_order=0)

int lo (int x)
{
  int r;
  int D.3623;

  r = step (x);
  if (r < 0) goto <D.3621>; else goto <D.3622>;
  <D.3621>:
  D.3623 = r;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3624>;
  <D.3622>:
  D.3623 = 0;
  goto <D.3624>;
  <D.3624>:
  return D.3623;
}



;; Function hi (hi, funcdef_no=1, decl_uid=3613, cgraph_uid=2, symbol_order=1)

int hi (int x)
{
  int r;
  int D.3627;

  r = step (x);
  if (r > 9) goto <D.3625>; else goto <D.3626>;
  <D.3625>:
  D.3627 = r;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3628>;
  <D.3626>:
  D.3627 = 9;
  goto <D.3628>;
  <D.3628>:
  return D.3627;
}



;; Function sel (sel, funcdef_no=2, decl_uid=3617, cgraph_uid=3, symbol_order=2)

int sel (int x)
{
  int r;
  int D.3631;

  r = step (x);
  if (r < 0) goto <D.3629>; else goto <D.3630>;
  <D.3629>:
  D.3631 = other ();
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3632>;
  <D.3630>:
  D.3631 = 0;
  goto <D.3632>;
  <D.3632>:
  return D.3631;
}


