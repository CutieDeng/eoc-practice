
;; Function c1 (c1, funcdef_no=0, decl_uid=3605, cgraph_uid=1, symbol_order=0)

double c1 (double x)
{
  double D.3639;

  D.3639 = ABS_EXPR <x>;
  goto <D.3640>;
  <D.3640>:
  return D.3639;
}



;; Function c2 (c2, funcdef_no=1, decl_uid=3608, cgraph_uid=2, symbol_order=1)

double c2 (double x)
{
  double D.3642;
  double D.3641;

  D.3642 = ABS_EXPR <x>;
  D.3641 = -D.3642;
  goto <D.3643>;
  <D.3643>:
  return D.3641;
}



;; Function c4 (c4, funcdef_no=2, decl_uid=3611, cgraph_uid=3, symbol_order=2)

double c4 (double x)
{
  double D.3644;

  D.3644 = x;
  goto <D.3645>;
  <D.3645>:
  return D.3644;
}



;; Function c5 (c5, funcdef_no=3, decl_uid=3614, cgraph_uid=4, symbol_order=3)

double c5 (double x)
{
  double D.3646;

  D.3646 = x;
  goto <D.3647>;
  <D.3647>:
  return D.3646;
}



;; Function c6 (c6, funcdef_no=4, decl_uid=3618, cgraph_uid=5, symbol_order=4)

double c6 (double x, double y)
{
  double D.3648;

  _1 = ABS_EXPR <x>;
  D.3648 = __builtin_copysign (_1, y);
  goto <D.3649>;
  <D.3649>:
  return D.3648;
}



;; Function c7 (c7, funcdef_no=5, decl_uid=3621, cgraph_uid=6, symbol_order=5)

int c7 (unsigned int x)
{
  int D.3650;

  _1 = x & 1;
  D.3650 = __builtin_popcount (_1);
  goto <D.3651>;
  <D.3651>:
  return D.3650;
}



;; Function c8 (c8, funcdef_no=6, decl_uid=3624, cgraph_uid=7, symbol_order=6)

double c8 (double x)
{
  double D.3652;

  D.3652 = ABS_EXPR <x>;
  goto <D.3653>;
  <D.3653>:
  return D.3652;
}



;; Function c9 (c9, funcdef_no=7, decl_uid=3627, cgraph_uid=8, symbol_order=7)

float c9 (float x)
{
  float D.3654;

  D.3654 = ABS_EXPR <x>;
  goto <D.3655>;
  <D.3655>:
  return D.3654;
}



;; Function c10 (c10, funcdef_no=8, decl_uid=3630, cgraph_uid=9, symbol_order=8)

double c10 (double x)
{
  double D.3656;

  _1 = __builtin_trunc (x);
  D.3656 = _1;
  goto <D.3657>;
  <D.3657>:
  return D.3656;
}



;; Function c11 (c11, funcdef_no=9, decl_uid=3633, cgraph_uid=10, symbol_order=9)

int c11 (double x)
{
  int D.3658;

  _1 = x unord x;
  D.3658 = (int) _1;
  goto <D.3659>;
  <D.3659>:
  return D.3658;
}



;; Function c12 (c12, funcdef_no=10, decl_uid=3636, cgraph_uid=11, symbol_order=10)

double c12 (double x)
{
  double D.3660;

  _1 = -x;
  D.3660 = __builtin_copysign (_1, x);
  goto <D.3661>;
  <D.3661>:
  return D.3660;
}


