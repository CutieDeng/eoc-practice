
;; Function f1 (f1, funcdef_no=0, decl_uid=3609, cgraph_uid=1, symbol_order=0)

int f1 (char * s)
{
  char c;
  int D.3649;

  c = *s;
  _1 = c == 45;
  _2 = c == 47;
  _3 = _1 | _2;
  D.3649 = (int) _3;
  goto <D.3650>;
  <D.3650>:
  return D.3649;
}



;; Function f2 (f2, funcdef_no=1, decl_uid=3613, cgraph_uid=2, symbol_order=1)

int f2 (int x)
{
  int D.3651;

  _1 = x == 43;
  _2 = x == 75;
  _3 = _1 | _2;
  D.3651 = (int) _3;
  goto <D.3652>;
  <D.3652>:
  return D.3651;
}



;; Function f3 (f3, funcdef_no=2, decl_uid=3616, cgraph_uid=3, symbol_order=2)

int f3 (int x)
{
  int D.3653;

  x.0_1 = (unsigned int) x;
  _2 = x.0_1 + 4294967294;
  _3 = _2 <= 3;
  D.3653 = (int) _3;
  goto <D.3654>;
  <D.3654>:
  return D.3653;
}



;; Function f4 (f4, funcdef_no=3, decl_uid=3619, cgraph_uid=4, symbol_order=3)

void f4 ()
{
  VID.1_1 = VID;
  if (VID.1_1 == 0) goto <D.3655>; else goto <D.3656>;
  <D.3655>:
  PID.2_2 = PID;
  if (PID.2_2 == 0) goto <D.3657>; else goto <D.3658>;
  <D.3657>:
  VID = 1;
  PID = 2;
  <D.3658>:
  <D.3656>:
  return;
}



;; Function f5 (f5, funcdef_no=4, decl_uid=3622, cgraph_uid=5, symbol_order=4)

int f5 (int x)
{
  int D.3661;

  x.3_1 = (unsigned int) x;
  _2 = x.3_1 + 4294967293;
  if (_2 <= 1) goto <D.3659>; else goto <D.3660>;
  <D.3659>:
  D.3661 = g (x);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3662>;
  <D.3660>:
  D.3661 = 0;
  goto <D.3662>;
  <D.3662>:
  return D.3661;
}



;; Function f7 (f7, funcdef_no=5, decl_uid=3626, cgraph_uid=6, symbol_order=5)

int f7 (unsigned int x, unsigned int y)
{
  int D.3665;

  _1 = x <= 7;
  _2 = y <= 7;
  _3 = _1 & _2;
  if (_3 != 0) goto <D.3663>; else goto <D.3664>;
  <D.3663>:
  D.3665 = g (2);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3666>;
  <D.3664>:
  D.3665 = 0;
  goto <D.3666>;
  <D.3666>:
  return D.3665;
}



;; Function f8 (f8, funcdef_no=6, decl_uid=3630, cgraph_uid=7, symbol_order=6)

int f8 (int x, int y)
{
  int D.3669;

  _1 = x < 0;
  _2 = y < 0;
  _3 = _1 & _2;
  if (_3 != 0) goto <D.3667>; else goto <D.3668>;
  <D.3667>:
  D.3669 = g (3);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3670>;
  <D.3668>:
  D.3669 = 0;
  goto <D.3670>;
  <D.3670>:
  return D.3669;
}



;; Function f9 (f9, funcdef_no=7, decl_uid=3634, cgraph_uid=8, symbol_order=7)

int f9 (int x, short int y)
{
  int D.3673;

  _1 = x == 0;
  _2 = y == 0;
  _3 = _1 & _2;
  if (_3 != 0) goto <D.3671>; else goto <D.3672>;
  <D.3671>:
  D.3673 = g (4);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3674>;
  <D.3672>:
  D.3673 = 0;
  goto <D.3674>;
  <D.3674>:
  return D.3673;
}



;; Function f6 (f6, funcdef_no=8, decl_uid=3638, cgraph_uid=9, symbol_order=8)

int f6 (int x, int y)
{
  int D.3677;

  _1 = x == -1;
  _2 = y == -1;
  _3 = _1 & _2;
  if (_3 != 0) goto <D.3675>; else goto <D.3676>;
  <D.3675>:
  D.3677 = g (1);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3678>;
  <D.3676>:
  D.3677 = 0;
  goto <D.3678>;
  <D.3678>:
  return D.3677;
}



;; Function f10 (f10, funcdef_no=9, decl_uid=3642, cgraph_uid=10, symbol_order=9)

int f10 (int x, unsigned int y)
{
  int D.3679;

  y.4_1 = (int) y;
  _2 = x | y.4_1;
  _3 = _2 != 0;
  D.3679 = (int) _3;
  goto <D.3680>;
  <D.3680>:
  return D.3679;
}



;; Function f11 (f11, funcdef_no=10, decl_uid=3646, cgraph_uid=11, symbol_order=10)

int f11 (int x, int y)
{
  int D.3683;

  _1 = x | y;
  if (_1 == 0) goto <D.3681>; else goto <D.3682>;
  <D.3681>:
  D.3683 = g (5);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3684>;
  <D.3682>:
  D.3683 = 0;
  goto <D.3684>;
  <D.3684>:
  return D.3683;
}


