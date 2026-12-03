
;; Function k1 (k1, funcdef_no=0, decl_uid=3605, cgraph_uid=1, symbol_order=0)

double k1 (double x)
{
  double _2;

  <bb 2> [local count: 1073741824]:
  _2 = -x_1(D);
  return _2;

}



;; Function k2 (k2, funcdef_no=1, decl_uid=3609, cgraph_uid=2, symbol_order=1)

double k2 (double x)
{
  <bb 2> [local count: 1073741824]:
  return x_1(D);

}



;; Function k3 (k3, funcdef_no=2, decl_uid=3613, cgraph_uid=3, symbol_order=2)

double k3 (double x)
{
  <bb 2> [local count: 1073741824]:
  return x_1(D);

}



;; Function k4 (k4, funcdef_no=3, decl_uid=3617, cgraph_uid=4, symbol_order=3)

double k4 (double x)
{
  double _2;

  <bb 2> [local count: 1073741824]:
  _2 = x_1(D) + 0.0;
  return _2;

}



;; Function k5 (k5, funcdef_no=4, decl_uid=3621, cgraph_uid=5, symbol_order=4)

int k5 (int i)
{
  _Bool _1;
  int _3;

  <bb 2> [local count: 1073741824]:
  _1 = i_2(D) <= 0;
  _3 = (int) _1;
  return _3;

}



;; Function k6 (k6, funcdef_no=5, decl_uid=3625, cgraph_uid=6, symbol_order=5)

int k6 (unsigned char c)
{
  <bb 2> [local count: 1073741824]:
  return 0;

}



;; Function k7 (k7, funcdef_no=6, decl_uid=3629, cgraph_uid=7, symbol_order=6)

int k7 (double x)
{
  <bb 2> [local count: 1073741824]:
  return 0;

}



;; Function k9 (k9, funcdef_no=7, decl_uid=3633, cgraph_uid=8, symbol_order=7)

float k9 (float x)
{
  <bb 2> [local count: 1073741824]:
  return x_1(D);

}



;; Function k10 (k10, funcdef_no=8, decl_uid=3637, cgraph_uid=9, symbol_order=8)

double k10 (double x)
{
  double _2;

  <bb 2> [local count: 1073741824]:
  _2 = x_1(D) * 5.0e-1;
  return _2;

}



;; Function k11 (k11, funcdef_no=9, decl_uid=3641, cgraph_uid=10, symbol_order=9)

double k11 (double x)
{
  <bb 2> [local count: 1073741824]:
  return x_1(D);

}



;; Function k14 (k14, funcdef_no=10, decl_uid=3645, cgraph_uid=11, symbol_order=10)

double k14 (double x)
{
  double y;
  double _3;

  <bb 2> [local count: 1073741824]:
  y_2 = ABS_EXPR <x_1(D)>;
  _3 = -y_2;
  return _3;

}



;; Function k15 (k15, funcdef_no=11, decl_uid=3650, cgraph_uid=12, symbol_order=11)

double k15 (double x, int c)
{
  double iftmp.0_1;
  double iftmp.0_4;

  <bb 2> [local count: 1073741824]:
  if (c_2(D) != 0)
    goto <bb 3>; [50.00%]
  else
    goto <bb 4>; [50.00%]

  <bb 3> [local count: 536870913]:
  iftmp.0_4 = ABS_EXPR <x_3(D)>;

  <bb 4> [local count: 1073741824]:
  # iftmp.0_1 = PHI <iftmp.0_4(3), 2.0e+0(2)>
  return iftmp.0_1;

}



;; Function k16 (k16, funcdef_no=12, decl_uid=3655, cgraph_uid=13, symbol_order=12)

int k16 (double x, double z)
{
  double y;
  _Bool _6;
  int _7;

  <bb 2> [local count: 1073741824]:
  y_3 = ABS_EXPR <x_2(D)>;
  _6 = y_3 < z_4(D);
  _7 = (int) _6;
  return _7;

}



;; Function k17 (k17, funcdef_no=13, decl_uid=3661, cgraph_uid=14, symbol_order=13)

float k17 (float x, int c)
{
  float y;

  <bb 2> [local count: 1073741824]:
  y_3 = ABS_EXPR <x_2(D)>;
  if (c_4(D) != 0)
    goto <bb 3>; [50.00%]
  else
    goto <bb 4>; [50.00%]

  <bb 3> [local count: 536870913]:
  y_5 = -y_3;

  <bb 4> [local count: 1073741824]:
  # y_1 = PHI <y_3(2), y_5(3)>
  return y_1;

}



;; Function k18 (k18, funcdef_no=14, decl_uid=3667, cgraph_uid=15, symbol_order=14)

int k18 (double x, int c, double w)
{
  _Bool _1;
  double iftmp.1_2;
  int _3;
  double iftmp.1_6;
  int _8;

  <bb 2> [local count: 1073741824]:
  if (c_4(D) != 0)
    goto <bb 3>; [50.00%]
  else
    goto <bb 4>; [50.00%]

  <bb 3> [local count: 536870913]:
  iftmp.1_6 = ABS_EXPR <x_5(D)>;

  <bb 4> [local count: 1073741824]:
  # iftmp.1_2 = PHI <iftmp.1_6(3), 3.0e+0(2)>
  if (iftmp.1_2 < w_7(D))
    goto <bb 6>; [21.72%]
  else
    goto <bb 5>; [78.28%]

  <bb 5> [local count: 840525097]:
  _1 = iftmp.1_2 < -2.0e+0;
  _8 = (int) _1;

  <bb 6> [local count: 1073741824]:
  # _3 = PHI <7(4), _8(5)>
  return _3;

}



;; Function k19 (k19, funcdef_no=15, decl_uid=3672, cgraph_uid=16, symbol_order=15)

int k19 (double x, int c)
{
  int r;
  _Bool _1;
  double iftmp.2_5;

  <bb 2> [local count: 1073741824]:
  iftmp.2_5 = ABS_EXPR <x_4(D)>;
  if (c_3(D) > 1)
    goto <bb 3>; [29.50%]
  else
    goto <bb 4>; [70.50%]

  <bb 3> [local count: 316753840]:
  _1 = iftmp.2_5 >= -1.0e+0;
  r_6 = (int) _1;

  <bb 4> [local count: 1073741824]:
  # r_2 = PHI <0(2), r_6(3)>
  return r_2;

}



;; Function k20 (k20, funcdef_no=16, decl_uid=3678, cgraph_uid=17, symbol_order=16)

double k20 (double x, double * p)
{
  double y;

  <bb 2> [local count: 1073741824]:
  y_2 = ABS_EXPR <x_1(D)>;
  *p_4(D) = y_2;
  return y_2;

}


