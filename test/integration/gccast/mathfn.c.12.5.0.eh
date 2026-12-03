
;; Function m1 (m1, funcdef_no=0, decl_uid=3608, cgraph_uid=1, symbol_order=2)

double m1 (double x, double e)
{
  double D.3646;

  _1 = ABS_EXPR <x>;
  D.3646 = __builtin_pow (_1, e);
  goto <D.3647>;
  <D.3647>:
  return D.3646;
}



;; Function m2 (m2, funcdef_no=1, decl_uid=3611, cgraph_uid=2, symbol_order=3)

double m2 (double x)
{
  double D.3648;

  D.3648 = __builtin_tan (x);
  goto <D.3649>;
  <D.3649>:
  return D.3648;
}



;; Function m3 (m3, funcdef_no=2, decl_uid=3614, cgraph_uid=3, symbol_order=4)

double m3 (double x)
{
  double D.3650;

  _1 = __builtin_exp (x);
  _2 = __builtin_log (x);
  D.3650 = _1 + _2;
  goto <D.3651>;
  <D.3651>:
  return D.3650;
}



;; Function m4 (m4, funcdef_no=3, decl_uid=3617, cgraph_uid=4, symbol_order=5)

double m4 (double x)
{
  double y;
  double D.3652;

  g = 1.0e+0;
  y = __builtin_cbrt (x);
  g.0_1 = g;
  D.3652 = y + g.0_1;
  goto <D.3653>;
  <D.3653>:
  return D.3652;
}



;; Function m5 (m5, funcdef_no=4, decl_uid=3622, cgraph_uid=5, symbol_order=6)

double m5 (double x, double * p)
{
  double y;
  double D.3654;

  *p = 2.0e+0;
  y = __builtin_sin (x);
  _1 = *p;
  D.3654 = y + _1;
  goto <D.3655>;
  <D.3655>:
  return D.3654;
}



;; Function m6 (m6, funcdef_no=5, decl_uid=3626, cgraph_uid=6, symbol_order=7)

int m6 (double x)
{
  int D.3656;

  gi = 3;
  __builtin_cos (x);
  D.3656 = gi;
  goto <D.3657>;
  <D.3657>:
  return D.3656;
}



;; Function m7 (m7, funcdef_no=6, decl_uid=3629, cgraph_uid=7, symbol_order=8)

double m7 (double x)
{
  double y;
  double D.3658;

  y = __builtin_atan2 (x, 1.0e+0);
  g = y;
  D.3658 = __builtin_atan2 (x, 1.0e+0);
  goto <D.3659>;
  <D.3659>:
  return D.3658;
}



;; Function m8 (m8, funcdef_no=7, decl_uid=3633, cgraph_uid=8, symbol_order=9)

float m8 (float x)
{
  float D.3660;

  _1 = __builtin_expf (x);
  _2 = __builtin_logf (x);
  D.3660 = _1 * _2;
  goto <D.3661>;
  <D.3661>:
  return D.3660;
}



;; Function m9 (m9, funcdef_no=8, decl_uid=3636, cgraph_uid=9, symbol_order=10)

double m9 (double x)
{
  double b;
  double a;
  double D.3662;

  a = __builtin_fmod (x, 3.0e+0);
  b = __builtin_fmod (x, 3.0e+0);
  D.3662 = a - b;
  goto <D.3663>;
  <D.3663>:
  return D.3662;
}



;; Function m10 (m10, funcdef_no=9, decl_uid=3642, cgraph_uid=10, symbol_order=11)

double m10 (double x, int c)
{
  double y;
  double D.3668;
  double iftmp.1;

  if (c != 0) goto <D.3665>; else goto <D.3666>;
  <D.3665>:
  iftmp.1 = ABS_EXPR <x>;
  goto <D.3667>;
  <D.3666>:
  iftmp.1 = 2.0e+0;
  <D.3667>:
  y = iftmp.1;
  _1 = __builtin_fmax (y, 1.0e+0);
  _2 = __builtin_cbrt (y);
  D.3668 = _1 + _2;
  goto <D.3669>;
  <D.3669>:
  return D.3668;
}


