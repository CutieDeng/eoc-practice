
;; Function h1 (h1, funcdef_no=0, decl_uid=3605, cgraph_uid=1, symbol_order=0)

int h1 ()
{
  double d;
  int D.3655;

  d = 2.75e+0;
  D.3655 = (int) d;
  goto <D.3656>;
  <D.3656>:
  return D.3655;
}



;; Function h2 (h2, funcdef_no=1, decl_uid=3609, cgraph_uid=2, symbol_order=1)

int h2 ()
{
  double d;
  int D.3657;

  d = -1.000000000000000019884624838656e+30;
  D.3657 = (int) d;
  goto <D.3658>;
  <D.3658>:
  return D.3657;
}



;; Function h3 (h3, funcdef_no=2, decl_uid=3613, cgraph_uid=3, symbol_order=2)

double h3 ()
{
  int i;
  double D.3659;

  i = 7;
  D.3659 = (double) i;
  goto <D.3660>;
  <D.3660>:
  return D.3659;
}



;; Function h4 (h4, funcdef_no=3, decl_uid=3617, cgraph_uid=4, symbol_order=3)

float h4 ()
{
  int i;
  float D.3661;

  i = 16777217;
  D.3661 = (float) i;
  goto <D.3662>;
  <D.3662>:
  return D.3661;
}



;; Function h5 (h5, funcdef_no=4, decl_uid=3621, cgraph_uid=5, symbol_order=4)

float h5 ()
{
  double d;
  float D.3663;

  d = 1.000000000000000055511151231257827021181583404541015625e-1;
  D.3663 = (float) d;
  goto <D.3664>;
  <D.3664>:
  return D.3663;
}



;; Function h6 (h6, funcdef_no=5, decl_uid=3625, cgraph_uid=6, symbol_order=5)

double h6 ()
{
  float f;
  double D.3665;

  f = 1.00000001490116119384765625e-1;
  D.3665 = (double) f;
  goto <D.3666>;
  <D.3666>:
  return D.3665;
}



;; Function h7 (h7, funcdef_no=6, decl_uid=3629, cgraph_uid=7, symbol_order=6)

double h7 (double x)
{
  double c;
  double D.3667;

  c = 2.0e+0;
  D.3667 = __builtin_copysign (x, c);
  goto <D.3668>;
  <D.3668>:
  return D.3667;
}



;; Function h8 (h8, funcdef_no=7, decl_uid=3633, cgraph_uid=8, symbol_order=7)

double h8 (double x)
{
  double c;
  double D.3669;

  c = -0.0;
  D.3669 = __builtin_copysign (x, c);
  goto <D.3670>;
  <D.3670>:
  return D.3669;
}



;; Function h9 (h9, funcdef_no=8, decl_uid=3640, cgraph_uid=9, symbol_order=8)

void h9 (struct S * p)
{
  struct S s;

  s.a = 0.0;
  s.b = 0.0;
  *p = s;
  s = {CLOBBER(eol)};
  return;
}



;; Function h10 (h10, funcdef_no=9, decl_uid=3644, cgraph_uid=10, symbol_order=9)

void h10 (struct S * p)
{
  struct S s;

  s.a = -0.0;
  s.b = 0.0;
  *p = s;
  s = {CLOBBER(eol)};
  return;
}



;; Function h11 (h11, funcdef_no=10, decl_uid=3648, cgraph_uid=11, symbol_order=10)

int h11 (double x)
{
  int D.3671;

  _1 = x > -2.0e+0;
  D.3671 = (int) _1;
  goto <D.3672>;
  <D.3672>:
  return D.3671;
}



;; Function h12 (h12, funcdef_no=11, decl_uid=3651, cgraph_uid=12, symbol_order=11)

unsigned int h12 ()
{
  double d;
  unsigned int D.3673;

  d = 3.0e+9;
  D.3673 = (unsigned int) d;
  goto <D.3674>;
  <D.3674>:
  return D.3673;
}


