
;; Function k1 (k1, funcdef_no=0, decl_uid=3605, cgraph_uid=1, symbol_order=0)

double k1 (double x)
{
  double m;
  double D.3682;

  m = -1.0e+0;
  D.3682 = x * m;
  goto <D.3683>;
  <D.3683>:
  return D.3682;
}



;; Function k2 (k2, funcdef_no=1, decl_uid=3609, cgraph_uid=2, symbol_order=1)

double k2 (double x)
{
  double one;
  double D.3684;

  one = 1.0e+0;
  D.3684 = x / one;
  goto <D.3685>;
  <D.3685>:
  return D.3684;
}



;; Function k3 (k3, funcdef_no=2, decl_uid=3613, cgraph_uid=3, symbol_order=2)

double k3 (double x)
{
  double z;
  double D.3686;

  z = 0.0;
  D.3686 = x - z;
  goto <D.3687>;
  <D.3687>:
  return D.3686;
}



;; Function k4 (k4, funcdef_no=3, decl_uid=3617, cgraph_uid=4, symbol_order=3)

double k4 (double x)
{
  double z;
  double D.3688;

  z = 0.0;
  D.3688 = x + z;
  goto <D.3689>;
  <D.3689>:
  return D.3688;
}



;; Function k5 (k5, funcdef_no=4, decl_uid=3621, cgraph_uid=5, symbol_order=4)

int k5 (int i)
{
  double d;
  int D.3690;

  d = (double) i;
  _1 = d < 5.0e-1;
  D.3690 = (int) _1;
  goto <D.3691>;
  <D.3691>:
  return D.3690;
}



;; Function k6 (k6, funcdef_no=5, decl_uid=3625, cgraph_uid=6, symbol_order=5)

int k6 (unsigned char c)
{
  double d;
  int D.3692;

  d = (double) c;
  _1 = d > 3.0e+2;
  D.3692 = (int) _1;
  goto <D.3693>;
  <D.3693>:
  return D.3692;
}



;; Function k7 (k7, funcdef_no=6, decl_uid=3629, cgraph_uid=7, symbol_order=6)

int k7 (double x)
{
  double y;
  int D.3694;

  y = ABS_EXPR <x>;
  _1 = y < 0.0;
  D.3694 = (int) _1;
  goto <D.3695>;
  <D.3695>:
  return D.3694;
}



;; Function k9 (k9, funcdef_no=7, decl_uid=3633, cgraph_uid=8, symbol_order=7)

float k9 (float x)
{
  float z;
  float D.3696;

  z = 0.0;
  D.3696 = x - z;
  goto <D.3697>;
  <D.3697>:
  return D.3696;
}



;; Function k10 (k10, funcdef_no=8, decl_uid=3637, cgraph_uid=9, symbol_order=8)

double k10 (double x)
{
  double two;
  double D.3698;

  two = 2.0e+0;
  D.3698 = x / two;
  goto <D.3699>;
  <D.3699>:
  return D.3698;
}



;; Function k11 (k11, funcdef_no=9, decl_uid=3641, cgraph_uid=10, symbol_order=9)

double k11 (double x)
{
  double y;
  double D.3700;

  y = -x;
  D.3700 = -y;
  goto <D.3701>;
  <D.3701>:
  return D.3700;
}



;; Function k14 (k14, funcdef_no=10, decl_uid=3645, cgraph_uid=11, symbol_order=10)

double k14 (double x)
{
  double y;
  double D.3702;

  y = ABS_EXPR <x>;
  D.3702 = -y;
  goto <D.3703>;
  <D.3703>:
  return D.3702;
}



;; Function k15 (k15, funcdef_no=11, decl_uid=3650, cgraph_uid=12, symbol_order=11)

double k15 (double x, int c)
{
  double y;
  double D.3708;
  double iftmp.0;

  if (c != 0) goto <D.3705>; else goto <D.3706>;
  <D.3705>:
  iftmp.0 = ABS_EXPR <x>;
  goto <D.3707>;
  <D.3706>:
  iftmp.0 = 2.0e+0;
  <D.3707>:
  y = iftmp.0;
  D.3708 = y;
  goto <D.3709>;
  <D.3709>:
  return D.3708;
}



;; Function k16 (k16, funcdef_no=12, decl_uid=3655, cgraph_uid=13, symbol_order=12)

int k16 (double x, double z)
{
  double w;
  double y;
  int D.3712;

  y = ABS_EXPR <x>;
  w = y;
  if (w < z) goto <D.3710>; else goto <D.3711>;
  <D.3710>:
  D.3712 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3713>;
  <D.3711>:
  D.3712 = 0;
  goto <D.3713>;
  <D.3713>:
  return D.3712;
}



;; Function k17 (k17, funcdef_no=13, decl_uid=3661, cgraph_uid=14, symbol_order=13)

float k17 (float x, int c)
{
  float y;
  float D.3716;

  y = ABS_EXPR <x>;
  if (c != 0) goto <D.3714>; else goto <D.3715>;
  <D.3714>:
  y = -y;
  <D.3715>:
  D.3716 = y;
  goto <D.3717>;
  <D.3717>:
  return D.3716;
}



;; Function k18 (k18, funcdef_no=14, decl_uid=3667, cgraph_uid=15, symbol_order=14)

int k18 (double x, int c, double w)
{
  double y;
  int D.3724;
  double iftmp.1;

  if (c != 0) goto <D.3719>; else goto <D.3720>;
  <D.3719>:
  iftmp.1 = ABS_EXPR <x>;
  goto <D.3721>;
  <D.3720>:
  iftmp.1 = 3.0e+0;
  <D.3721>:
  y = iftmp.1;
  if (y < w) goto <D.3722>; else goto <D.3723>;
  <D.3722>:
  D.3724 = 7;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3725>;
  <D.3723>:
  _1 = y < -2.0e+0;
  D.3724 = (int) _1;
  goto <D.3725>;
  <D.3725>:
  return D.3724;
}



;; Function k19 (k19, funcdef_no=15, decl_uid=3672, cgraph_uid=16, symbol_order=15)

int k19 (double x, int c)
{
  int r;
  double y;
  int D.3732;
  double iftmp.2;

  if (c != 0) goto <D.3727>; else goto <D.3728>;
  <D.3727>:
  iftmp.2 = ABS_EXPR <x>;
  goto <D.3729>;
  <D.3728>:
  iftmp.2 = 3.0e+0;
  <D.3729>:
  y = iftmp.2;
  r = 0;
  if (c > 1) goto <D.3730>; else goto <D.3731>;
  <D.3730>:
  _1 = y >= -1.0e+0;
  r = (int) _1;
  <D.3731>:
  D.3732 = r;
  goto <D.3733>;
  <D.3733>:
  return D.3732;
}



;; Function k20 (k20, funcdef_no=16, decl_uid=3678, cgraph_uid=17, symbol_order=16)

double k20 (double x, double * p)
{
  double y;
  double D.3734;

  y = ABS_EXPR <x>;
  *p = y;
  _1 = *p;
  D.3734 = __builtin_copysign (_1, y);
  goto <D.3735>;
  <D.3735>:
  return D.3734;
}


