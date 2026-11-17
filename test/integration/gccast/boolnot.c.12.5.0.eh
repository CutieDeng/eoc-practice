
;; Function b1 (b1, funcdef_no=0, decl_uid=3607, cgraph_uid=1, symbol_order=0)

int b1 (_Bool b)
{
  int D.3643;

  _1 = ~b;
  if (_1 != 0) goto <D.3641>; else goto <D.3642>;
  <D.3641>:
  D.3643 = 0;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3644>;
  <D.3642>:
  D.3643 = h (3);
  goto <D.3644>;
  <D.3644>:
  return D.3643;
}



;; Function b2 (b2, funcdef_no=1, decl_uid=3610, cgraph_uid=2, symbol_order=1)

int b2 (_Bool b)
{
  int D.3645;

  _1 = ~b;
  D.3645 = (int) _1;
  goto <D.3646>;
  <D.3646>:
  return D.3645;
}



;; Function b3 (b3, funcdef_no=2, decl_uid=3613, cgraph_uid=3, symbol_order=2)

_Bool b3 (_Bool b)
{
  _Bool D.3647;

  _1 = (int) b;
  _2 = _1 != 0;
  _3 = ~_2;
  _4 = (int) _3;
  D.3647 = (_Bool) _4;
  goto <D.3648>;
  <D.3648>:
  return D.3647;
}



;; Function b4 (b4, funcdef_no=3, decl_uid=3617, cgraph_uid=4, symbol_order=3)

int b4 (_Bool b, _Bool c)
{
  int D.3653;

  _1 = ~b;
  if (_1 != 0) goto <D.3649>; else goto <D.3650>;
  <D.3649>:
  if (c != 0) goto <D.3651>; else goto <D.3652>;
  <D.3651>:
  D.3653 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3654>;
  <D.3652>:
  <D.3650>:
  D.3653 = h (4);
  goto <D.3654>;
  <D.3654>:
  return D.3653;
}



;; Function b5 (b5, funcdef_no=4, decl_uid=3620, cgraph_uid=5, symbol_order=4)

int b5 (_Bool * p)
{
  int n;
  int D.3655;

  n = 0;
  goto <D.3624>;
  <D.3625>:
  n = h (n);
  <D.3624>:
  _1 = *p;
  _2 = ~_1;
  if (_2 != 0) goto <D.3625>; else goto <D.3623>;
  <D.3623>:
  D.3655 = n;
  goto <D.3656>;
  <D.3656>:
  return D.3655;
}



;; Function b6 (b6, funcdef_no=5, decl_uid=3627, cgraph_uid=6, symbol_order=5)

int b6 (int x)
{
  int D.3659;

  if (x == 0) goto <D.3657>; else goto <D.3658>;
  <D.3657>:
  D.3659 = 0;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3660>;
  <D.3658>:
  D.3659 = h (5);
  goto <D.3660>;
  <D.3660>:
  return D.3659;
}



;; Function b7 (b7, funcdef_no=6, decl_uid=3630, cgraph_uid=7, symbol_order=6)

int b7 (unsigned char c)
{
  int D.3663;

  if (c == 0) goto <D.3661>; else goto <D.3662>;
  <D.3661>:
  D.3663 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3664>;
  <D.3662>:
  _1 = (int) c;
  D.3663 = h (_1);
  goto <D.3664>;
  <D.3664>:
  return D.3663;
}



;; Function b8 (b8, funcdef_no=7, decl_uid=3633, cgraph_uid=8, symbol_order=7)

int b8 (unsigned int x)
{
  unsigned int y;
  int D.3667;

  y = ~x;
  if (y <= 4) goto <D.3665>; else goto <D.3666>;
  <D.3665>:
  D.3667 = h (1);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3668>;
  <D.3666>:
  D.3667 = 0;
  goto <D.3668>;
  <D.3668>:
  return D.3667;
}



;; Function b9 (b9, funcdef_no=8, decl_uid=3637, cgraph_uid=9, symbol_order=8)

int b9 (unsigned int u)
{
  int s;
  int D.3671;

  s = (int) u;
  if (s == 7) goto <D.3669>; else goto <D.3670>;
  <D.3669>:
  D.3671 = h (2);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3672>;
  <D.3670>:
  D.3671 = 0;
  goto <D.3672>;
  <D.3672>:
  return D.3671;
}


