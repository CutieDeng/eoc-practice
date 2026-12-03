
;; Function d1 (d1, funcdef_no=0, decl_uid=4463, cgraph_uid=2, symbol_order=1)

double d1 (double x)
{
  double D.4501;

  D.4501 = __builtin_sqrt (x);
  goto <D.4502>;
  <D.4502>:
  return D.4501;
}



;; Function d2 (d2, funcdef_no=1, decl_uid=4466, cgraph_uid=3, symbol_order=2)

void d2 (double x)
{
  __builtin_log (x);
  return;
}



;; Function d3 (d3, funcdef_no=2, decl_uid=4469, cgraph_uid=4, symbol_order=3)

void d3 (double x)
{
  __builtin_acos (x);
  return;
}



;; Function d4 (d4, funcdef_no=3, decl_uid=4473, cgraph_uid=5, symbol_order=4)

double d4 (double x, double y)
{
  double r;
  double D.4503;

  r = __builtin_sqrt (x);
  D.4503 = r + y;
  goto <D.4504>;
  <D.4504>:
  return D.4503;
}



;; Function d5 (d5, funcdef_no=4, decl_uid=4477, cgraph_uid=6, symbol_order=5)

double d5 (double x)
{
  double r;
  double D.4505;

  r = __builtin_sqrt (x);
  g = r;
  D.4505 = r;
  goto <D.4506>;
  <D.4506>:
  return D.4505;
}



;; Function d6 (d6, funcdef_no=5, decl_uid=4481, cgraph_uid=7, symbol_order=6)

void d6 (double y)
{
  __builtin_pow (2.0e+0, y);
  return;
}



;; Function d7 (d7, funcdef_no=6, decl_uid=4485, cgraph_uid=8, symbol_order=7)

void d7 (int i, double y)
{
  _1 = (double) i;
  __builtin_pow (_1, y);
  return;
}



;; Function d8 (d8, funcdef_no=7, decl_uid=4488, cgraph_uid=9, symbol_order=8)

float d8 (float x)
{
  float D.4507;

  D.4507 = __builtin_sqrtf (x);
  goto <D.4508>;
  <D.4508>:
  return D.4507;
}



;; Function d9 (d9, funcdef_no=8, decl_uid=4491, cgraph_uid=10, symbol_order=9)

void d9 (float x)
{
  __builtin_expf (x);
  return;
}



;; Function d10 (d10, funcdef_no=9, decl_uid=4494, cgraph_uid=11, symbol_order=10)

void d10 (double x)
{
  __builtin_cosh (x);
  return;
}



;; Function d11 (d11, funcdef_no=10, decl_uid=4498, cgraph_uid=12, symbol_order=11)

void d11 (unsigned char c, double y)
{
  _1 = (double) c;
  __builtin_pow (_1, y);
  return;
}


