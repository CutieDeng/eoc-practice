
;; Function m1 (m1, funcdef_no=0, decl_uid=4465, cgraph_uid=3, symbol_order=2)

double m1 (double x, double e)
{
  double D.4503;

  _1 = ABS_EXPR <x>;
  D.4503 = __builtin_pow (_1, e);
  goto <D.4504>;
  <D.4504>:
  return D.4503;
}



;; Function m2 (m2, funcdef_no=1, decl_uid=4468, cgraph_uid=4, symbol_order=3)

double m2 (double x)
{
  double D.4505;

  D.4505 = __builtin_tan (x);
  goto <D.4506>;
  <D.4506>:
  return D.4505;
}



;; Function m3 (m3, funcdef_no=2, decl_uid=4471, cgraph_uid=5, symbol_order=4)

double m3 (double x)
{
  double D.4507;

  _1 = __builtin_exp (x);
  _2 = __builtin_log (x);
  D.4507 = _1 + _2;
  goto <D.4508>;
  <D.4508>:
  return D.4507;
}



;; Function m4 (m4, funcdef_no=3, decl_uid=4474, cgraph_uid=6, symbol_order=5)

double m4 (double x)
{
  double y;
  double D.4509;

  g = 1.0e+0;
  y = __builtin_cbrt (x);
  g.0_1 = g;
  D.4509 = y + g.0_1;
  goto <D.4510>;
  <D.4510>:
  return D.4509;
}



;; Function m5 (m5, funcdef_no=4, decl_uid=4479, cgraph_uid=7, symbol_order=6)

double m5 (double x, double * p)
{
  double y;
  double D.4511;

  *p = 2.0e+0;
  y = __builtin_sin (x);
  _1 = *p;
  D.4511 = y + _1;
  goto <D.4512>;
  <D.4512>:
  return D.4511;
}



;; Function m6 (m6, funcdef_no=5, decl_uid=4483, cgraph_uid=8, symbol_order=7)

int m6 (double x)
{
  int D.4513;

  gi = 3;
  __builtin_cos (x);
  D.4513 = gi;
  goto <D.4514>;
  <D.4514>:
  return D.4513;
}



;; Function m7 (m7, funcdef_no=6, decl_uid=4486, cgraph_uid=9, symbol_order=8)

double m7 (double x)
{
  double y;
  double D.4515;

  y = __builtin_atan2 (x, 1.0e+0);
  g = y;
  D.4515 = __builtin_atan2 (x, 1.0e+0);
  goto <D.4516>;
  <D.4516>:
  return D.4515;
}



;; Function m8 (m8, funcdef_no=7, decl_uid=4490, cgraph_uid=10, symbol_order=9)

float m8 (float x)
{
  float D.4517;

  _1 = __builtin_expf (x);
  _2 = __builtin_logf (x);
  D.4517 = _1 * _2;
  goto <D.4518>;
  <D.4518>:
  return D.4517;
}



;; Function m9 (m9, funcdef_no=8, decl_uid=4493, cgraph_uid=11, symbol_order=10)

double m9 (double x)
{
  double b;
  double a;
  double D.4519;

  a = __builtin_fmod (x, 3.0e+0);
  b = __builtin_fmod (x, 3.0e+0);
  D.4519 = a - b;
  goto <D.4520>;
  <D.4520>:
  return D.4519;
}



;; Function m10 (m10, funcdef_no=9, decl_uid=4499, cgraph_uid=12, symbol_order=11)

double m10 (double x, int c)
{
  double y;
  double D.4524;

  if (c != 0) goto <D.4521>; else goto <D.4522>;
  <D.4521>:
  y = ABS_EXPR <x>;
  goto <D.4523>;
  <D.4522>:
  y = 2.0e+0;
  <D.4523>:
  _1 = __builtin_fmax (y, 1.0e+0);
  _2 = __builtin_cbrt (y);
  D.4524 = _1 + _2;
  goto <D.4525>;
  <D.4525>:
  return D.4524;
}


