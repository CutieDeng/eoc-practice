
;; Function k1 (k1, funcdef_no=0, decl_uid=3605, cgraph_uid=1, symbol_order=0)

double k1 (double x)
{
  double m;
  double D.3645;

  m = -1.0e+0;
  D.3645 = x * m;
  goto <D.3646>;
  <D.3646>:
  return D.3645;
}



;; Function k2 (k2, funcdef_no=1, decl_uid=3609, cgraph_uid=2, symbol_order=1)

double k2 (double x)
{
  double one;
  double D.3647;

  one = 1.0e+0;
  D.3647 = x / one;
  goto <D.3648>;
  <D.3648>:
  return D.3647;
}



;; Function k3 (k3, funcdef_no=2, decl_uid=3613, cgraph_uid=3, symbol_order=2)

double k3 (double x)
{
  double z;
  double D.3649;

  z = 0.0;
  D.3649 = x - z;
  goto <D.3650>;
  <D.3650>:
  return D.3649;
}



;; Function k4 (k4, funcdef_no=3, decl_uid=3617, cgraph_uid=4, symbol_order=3)

double k4 (double x)
{
  double z;
  double D.3651;

  z = 0.0;
  D.3651 = x + z;
  goto <D.3652>;
  <D.3652>:
  return D.3651;
}



;; Function k5 (k5, funcdef_no=4, decl_uid=3621, cgraph_uid=5, symbol_order=4)

int k5 (int i)
{
  double d;
  int D.3653;

  d = (double) i;
  _1 = d < 5.0e-1;
  D.3653 = (int) _1;
  goto <D.3654>;
  <D.3654>:
  return D.3653;
}



;; Function k6 (k6, funcdef_no=5, decl_uid=3625, cgraph_uid=6, symbol_order=5)

int k6 (unsigned char c)
{
  double d;
  int D.3655;

  d = (double) c;
  _1 = d > 3.0e+2;
  D.3655 = (int) _1;
  goto <D.3656>;
  <D.3656>:
  return D.3655;
}



;; Function k7 (k7, funcdef_no=6, decl_uid=3629, cgraph_uid=7, symbol_order=6)

int k7 (double x)
{
  double y;
  int D.3657;

  y = ABS_EXPR <x>;
  _1 = y < 0.0;
  D.3657 = (int) _1;
  goto <D.3658>;
  <D.3658>:
  return D.3657;
}



;; Function k9 (k9, funcdef_no=7, decl_uid=3633, cgraph_uid=8, symbol_order=7)

float k9 (float x)
{
  float z;
  float D.3659;

  z = 0.0;
  D.3659 = x - z;
  goto <D.3660>;
  <D.3660>:
  return D.3659;
}



;; Function k10 (k10, funcdef_no=8, decl_uid=3637, cgraph_uid=9, symbol_order=8)

double k10 (double x)
{
  double two;
  double D.3661;

  two = 2.0e+0;
  D.3661 = x / two;
  goto <D.3662>;
  <D.3662>:
  return D.3661;
}



;; Function k11 (k11, funcdef_no=9, decl_uid=3641, cgraph_uid=10, symbol_order=9)

double k11 (double x)
{
  double y;
  double D.3663;

  y = -x;
  D.3663 = -y;
  goto <D.3664>;
  <D.3664>:
  return D.3663;
}


