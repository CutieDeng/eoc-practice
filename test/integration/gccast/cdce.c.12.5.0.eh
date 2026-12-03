
;; Function d1 (d1, funcdef_no=0, decl_uid=3606, cgraph_uid=1, symbol_order=1)

double d1 (double x)
{
  double D.3644;

  D.3644 = __builtin_sqrt (x);
  goto <D.3645>;
  <D.3645>:
  return D.3644;
}



;; Function d2 (d2, funcdef_no=1, decl_uid=3609, cgraph_uid=2, symbol_order=2)

void d2 (double x)
{
  __builtin_log (x);
  return;
}



;; Function d3 (d3, funcdef_no=2, decl_uid=3612, cgraph_uid=3, symbol_order=3)

void d3 (double x)
{
  __builtin_acos (x);
  return;
}



;; Function d4 (d4, funcdef_no=3, decl_uid=3616, cgraph_uid=4, symbol_order=4)

double d4 (double x, double y)
{
  double r;
  double D.3646;

  r = __builtin_sqrt (x);
  D.3646 = r + y;
  goto <D.3647>;
  <D.3647>:
  return D.3646;
}



;; Function d5 (d5, funcdef_no=4, decl_uid=3620, cgraph_uid=5, symbol_order=5)

double d5 (double x)
{
  double r;
  double D.3648;

  r = __builtin_sqrt (x);
  g = r;
  D.3648 = r;
  goto <D.3649>;
  <D.3649>:
  return D.3648;
}



;; Function d6 (d6, funcdef_no=5, decl_uid=3624, cgraph_uid=6, symbol_order=6)

void d6 (double y)
{
  __builtin_pow (2.0e+0, y);
  return;
}



;; Function d7 (d7, funcdef_no=6, decl_uid=3628, cgraph_uid=7, symbol_order=7)

void d7 (int i, double y)
{
  _1 = (double) i;
  __builtin_pow (_1, y);
  return;
}



;; Function d8 (d8, funcdef_no=7, decl_uid=3631, cgraph_uid=8, symbol_order=8)

float d8 (float x)
{
  float D.3650;

  D.3650 = __builtin_sqrtf (x);
  goto <D.3651>;
  <D.3651>:
  return D.3650;
}



;; Function d9 (d9, funcdef_no=8, decl_uid=3634, cgraph_uid=9, symbol_order=9)

void d9 (float x)
{
  __builtin_expf (x);
  return;
}



;; Function d10 (d10, funcdef_no=9, decl_uid=3637, cgraph_uid=10, symbol_order=10)

void d10 (double x)
{
  __builtin_cosh (x);
  return;
}



;; Function d11 (d11, funcdef_no=10, decl_uid=3641, cgraph_uid=11, symbol_order=11)

void d11 (unsigned char c, double y)
{
  _1 = (double) c;
  __builtin_pow (_1, y);
  return;
}


