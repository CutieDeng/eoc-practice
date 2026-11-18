
;; Function a1 (a1, funcdef_no=0, decl_uid=3605, cgraph_uid=1, symbol_order=0)

int a1 (int a)
{
  int r;
  int D.3623;

  r = a;
  if (a < 0) goto <D.3621>; else goto <D.3622>;
  <D.3621>:
  r = -a;
  <D.3622>:
  D.3623 = r;
  goto <D.3624>;
  <D.3624>:
  return D.3623;
}



;; Function a2 (a2, funcdef_no=1, decl_uid=3609, cgraph_uid=2, symbol_order=1)

int a2 (int a)
{
  int r;
  int D.3627;

  r = a;
  if (a > 0) goto <D.3625>; else goto <D.3626>;
  <D.3625>:
  r = -a;
  <D.3626>:
  D.3627 = r;
  goto <D.3628>;
  <D.3628>:
  return D.3627;
}



;; Function a5 (a5, funcdef_no=2, decl_uid=3613, cgraph_uid=3, symbol_order=2)

int a5 (int a)
{
  int r;
  int D.3632;

  if (a < -5) goto <D.3629>; else goto <D.3631>;
  <D.3631>:
  if (a > 3) goto <D.3629>; else goto <D.3630>;
  <D.3629>:
  D.3632 = 0;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3635>;
  <D.3630>:
  r = a;
  if (a < 0) goto <D.3633>; else goto <D.3634>;
  <D.3633>:
  r = -a;
  <D.3634>:
  D.3632 = r;
  goto <D.3635>;
  <D.3635>:
  return D.3632;
}



;; Function a6 (a6, funcdef_no=3, decl_uid=3617, cgraph_uid=4, symbol_order=3)

int a6 (int a)
{
  int r;
  int D.3639;

  if (a >= -1) goto <D.3636>; else goto <D.3638>;
  <D.3638>:
  if (a < -10) goto <D.3636>; else goto <D.3637>;
  <D.3636>:
  D.3639 = 0;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3642>;
  <D.3637>:
  r = a;
  if (a > 0) goto <D.3640>; else goto <D.3641>;
  <D.3640>:
  r = -a;
  <D.3641>:
  D.3639 = r;
  goto <D.3642>;
  <D.3642>:
  return D.3639;
}


