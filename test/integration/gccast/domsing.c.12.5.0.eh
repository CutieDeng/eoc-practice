
;; Function le (le, funcdef_no=0, decl_uid=3611, cgraph_uid=1, symbol_order=0)

int le ()
{
  int r;
  int D.3627;

  r = get ();
  if (r < 0) goto <D.3625>; else goto <D.3626>;
  <D.3625>:
  say (r);
  D.3627 = r;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3630>;
  <D.3626>:
  if (r <= 0) goto <D.3628>; else goto <D.3629>;
  <D.3628>:
  say (0);
  D.3627 = -1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3630>;
  <D.3629>:
  D.3627 = 0;
  goto <D.3630>;
  <D.3630>:
  return D.3627;
}



;; Function ge (ge, funcdef_no=1, decl_uid=3615, cgraph_uid=2, symbol_order=1)

int ge (int x)
{
  int D.3633;

  if (x > 5) goto <D.3631>; else goto <D.3632>;
  <D.3631>:
  say (x);
  D.3633 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3636>;
  <D.3632>:
  if (x > 4) goto <D.3634>; else goto <D.3635>;
  <D.3634>:
  say (5);
  <D.3635>:
  D.3633 = 0;
  goto <D.3636>;
  <D.3636>:
  return D.3633;
}



;; Function lt (lt, funcdef_no=2, decl_uid=3618, cgraph_uid=3, symbol_order=2)

int lt (int x)
{
  int D.3639;

  if (x <= 2) goto <D.3637>; else goto <D.3638>;
  <D.3637>:
  say (x);
  D.3639 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3642>;
  <D.3638>:
  if (x <= 3) goto <D.3640>; else goto <D.3641>;
  <D.3640>:
  say (3);
  <D.3641>:
  D.3639 = 0;
  goto <D.3642>;
  <D.3642>:
  return D.3639;
}



;; Function asg (asg, funcdef_no=3, decl_uid=3621, cgraph_uid=4, symbol_order=3)

int asg (int r)
{
  _Bool z;
  int D.3645;

  if (r < 0) goto <D.3643>; else goto <D.3644>;
  <D.3643>:
  say (r);
  D.3645 = 2;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3646>;
  <D.3644>:
  z = r <= 0;
  D.3645 = keep (z);
  goto <D.3646>;
  <D.3646>:
  return D.3645;
}


