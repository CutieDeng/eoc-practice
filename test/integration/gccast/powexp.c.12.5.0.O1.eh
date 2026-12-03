
;; Function e1 (e1, funcdef_no=0, decl_uid=3605, cgraph_uid=1, symbol_order=0)

double e1 (double x)
{
  double D.3642;

  D.3642 = __builtin_pow (x, 2.0e+0);
  goto <D.3643>;
  <D.3643>:
  return D.3642;
}



;; Function e2 (e2, funcdef_no=1, decl_uid=3608, cgraph_uid=2, symbol_order=1)

double e2 (double x)
{
  double D.3644;

  D.3644 = 1.0e+0 / x;
  goto <D.3645>;
  <D.3645>:
  return D.3644;
}



;; Function e3 (e3, funcdef_no=2, decl_uid=3611, cgraph_uid=3, symbol_order=2)

double e3 (double x)
{
  double D.3646;

  D.3646 = __builtin_pow (x, 3.0e+0);
  goto <D.3647>;
  <D.3647>:
  return D.3646;
}



;; Function e4 (e4, funcdef_no=3, decl_uid=3614, cgraph_uid=4, symbol_order=3)

double e4 (double x)
{
  double D.3648;

  D.3648 = __builtin_powi (x, 5);
  goto <D.3649>;
  <D.3649>:
  return D.3648;
}



;; Function e5 (e5, funcdef_no=4, decl_uid=3617, cgraph_uid=5, symbol_order=4)

double e5 (double x)
{
  double D.3650;

  D.3650 = __builtin_powi (x, -3);
  goto <D.3651>;
  <D.3651>:
  return D.3650;
}



;; Function e6 (e6, funcdef_no=5, decl_uid=3620, cgraph_uid=6, symbol_order=5)

double e6 (double x)
{
  double D.3652;

  D.3652 = __builtin_powi (x, 13);
  goto <D.3653>;
  <D.3653>:
  return D.3652;
}



;; Function e7 (e7, funcdef_no=6, decl_uid=3623, cgraph_uid=7, symbol_order=6)

double e7 (int n)
{
  double D.3654;

  D.3654 = __builtin_powi (-1.0e+0, n);
  goto <D.3655>;
  <D.3655>:
  return D.3654;
}



;; Function e8 (e8, funcdef_no=7, decl_uid=3626, cgraph_uid=8, symbol_order=7)

float e8 (float x)
{
  float D.3656;

  D.3656 = __builtin_powif (x, 6);
  goto <D.3657>;
  <D.3657>:
  return D.3656;
}



;; Function e9 (e9, funcdef_no=8, decl_uid=3629, cgraph_uid=9, symbol_order=8)

double e9 (double x)
{
  double D.3658;

  D.3658 = 1.0e+0;
  goto <D.3659>;
  <D.3659>:
  return D.3658;
}



;; Function e10 (e10, funcdef_no=9, decl_uid=3633, cgraph_uid=10, symbol_order=9)

double e10 (double x, double y)
{
  double D.3660;

  _1 = __builtin_pow (x, 2.0e+0);
  _2 = __builtin_pow (y, 2.0e+0);
  D.3660 = _1 + _2;
  goto <D.3661>;
  <D.3661>:
  return D.3660;
}



;; Function e11 (e11, funcdef_no=10, decl_uid=3636, cgraph_uid=11, symbol_order=10)

double e11 (double x)
{
  double D.3662;

  D.3662 = __builtin_powi (x, 300);
  goto <D.3663>;
  <D.3663>:
  return D.3662;
}



;; Function e12 (e12, funcdef_no=11, decl_uid=3639, cgraph_uid=12, symbol_order=11)

float e12 (float x)
{
  float D.3664;

  D.3664 = __builtin_powf (x, 2.0e+0);
  goto <D.3665>;
  <D.3665>:
  return D.3664;
}


