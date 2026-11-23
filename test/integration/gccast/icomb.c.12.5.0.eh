
;; Function or_two_eq (or_two_eq, funcdef_no=0, decl_uid=3609, cgraph_uid=1, symbol_order=0)

int or_two_eq (int e)
{
  int D.3643;

  if (e == -35) goto <D.3641>; else goto <D.3642>;
  <D.3641>:
  D.3643 = 0;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3646>;
  <D.3642>:
  if (e == -541478725) goto <D.3644>; else goto <D.3645>;
  <D.3644>:
  D.3643 = 0;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3646>;
  <D.3645>:
  hit (e);
  D.3643 = e;
  goto <D.3646>;
  <D.3646>:
  return D.3643;
}



;; Function and_range (and_range, funcdef_no=1, decl_uid=3612, cgraph_uid=2, symbol_order=1)

int and_range (int x)
{
  int D.3651;

  if (x > 3) goto <D.3647>; else goto <D.3648>;
  <D.3647>:
  if (x <= 9) goto <D.3649>; else goto <D.3650>;
  <D.3649>:
  hit (x);
  <D.3650>:
  <D.3648>:
  D.3651 = x;
  goto <D.3652>;
  <D.3652>:
  return D.3651;
}



;; Function and_fold (and_fold, funcdef_no=2, decl_uid=3615, cgraph_uid=3, symbol_order=2)

int and_fold (int x)
{
  int D.3657;

  if (x > 4) goto <D.3653>; else goto <D.3654>;
  <D.3653>:
  if (x <= 5) goto <D.3655>; else goto <D.3656>;
  <D.3655>:
  hit (x);
  <D.3656>:
  <D.3654>:
  D.3657 = x;
  goto <D.3658>;
  <D.3658>:
  return D.3657;
}



;; Function and_empty (and_empty, funcdef_no=3, decl_uid=3618, cgraph_uid=4, symbol_order=3)

int and_empty (int x)
{
  int D.3663;

  if (x > 10) goto <D.3659>; else goto <D.3660>;
  <D.3659>:
  if (x <= 2) goto <D.3661>; else goto <D.3662>;
  <D.3661>:
  hit (x);
  <D.3662>:
  <D.3660>:
  D.3663 = x;
  goto <D.3664>;
  <D.3664>:
  return D.3663;
}



;; Function same_ops (same_ops, funcdef_no=4, decl_uid=3622, cgraph_uid=5, symbol_order=4)

int same_ops (int a, int b)
{
  int D.3670;

  if (a < b) goto <D.3665>; else goto <D.3666>;
  <D.3665>:
  hit (a);
  goto <D.3667>;
  <D.3666>:
  if (a == b) goto <D.3668>; else goto <D.3669>;
  <D.3668>:
  hit (a);
  <D.3669>:
  <D.3667>:
  D.3670 = a;
  goto <D.3671>;
  <D.3671>:
  return D.3670;
}



;; Function ne_le (ne_le, funcdef_no=5, decl_uid=3625, cgraph_uid=6, symbol_order=5)

int ne_le (int x)
{
  int D.3676;

  if (x != 7) goto <D.3672>; else goto <D.3673>;
  <D.3672>:
  if (x <= 7) goto <D.3674>; else goto <D.3675>;
  <D.3674>:
  hit (x);
  <D.3675>:
  <D.3673>:
  D.3676 = x;
  goto <D.3677>;
  <D.3677>:
  return D.3676;
}



;; Function with_stmt (with_stmt, funcdef_no=6, decl_uid=3629, cgraph_uid=7, symbol_order=6)

int with_stmt (int x, int y)
{
  int z;
  int D.3682;

  if (x > 0) goto <D.3678>; else goto <D.3679>;
  <D.3678>:
  z = y * 3;
  if (z > 4) goto <D.3680>; else goto <D.3681>;
  <D.3680>:
  hit (z);
  <D.3681>:
  <D.3679>:
  D.3682 = x;
  goto <D.3683>;
  <D.3683>:
  return D.3682;
}



;; Function undef_phi (undef_phi, funcdef_no=7, decl_uid=3634, cgraph_uid=8, symbol_order=7)

int undef_phi (int x, int y)
{
  int d;
  int D.3690;

  if (y != 0) goto <D.3684>; else goto <D.3685>;
  <D.3684>:
  d = get ();
  <D.3685>:
  if (x > 0) goto <D.3686>; else goto <D.3687>;
  <D.3686>:
  if (d != 0) goto <D.3688>; else goto <D.3689>;
  <D.3688>:
  hit (x);
  <D.3689>:
  <D.3687>:
  D.3690 = x;
  goto <D.3691>;
  <D.3691>:
  return D.3690;
}



;; Function or_fold (or_fold, funcdef_no=8, decl_uid=3638, cgraph_uid=9, symbol_order=8)

int or_fold (int x)
{
  int D.3694;

  if (x <= 4) goto <D.3692>; else goto <D.3693>;
  <D.3692>:
  D.3694 = 0;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3697>;
  <D.3693>:
  if (x == 5) goto <D.3695>; else goto <D.3696>;
  <D.3695>:
  D.3694 = 0;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3697>;
  <D.3696>:
  hit (x);
  D.3694 = x;
  goto <D.3697>;
  <D.3697>:
  return D.3694;
}


