
;; Function d1 (d1, funcdef_no=0, decl_uid=4463, cgraph_uid=2, symbol_order=1)

double d1 (double x)
{
  _Bool DCE_COND_LB_TEST.13;
  double DCE_COND_LB.12;
  double _4;
  double _7;
  double _8;

  <bb 2> [local count: 1073741824]:
  DCE_COND_LB_TEST.13_6 = x_2(D) u>= 0.0;
  if (DCE_COND_LB_TEST.13_6 != 0)
    goto <bb 3>; [99.95%]
  else
    goto <bb 4>; [0.05%]

  <bb 3> [local count: 1073204960]:
  _4 = .SQRT (x_2(D));
  goto <bb 5>; [100.00%]

  <bb 4> [local count: 536864]:
  _7 = __builtin_sqrt (x_2(D));

  <bb 5> [local count: 1073741824]:
  # _8 = PHI <_7(4), _4(3)>
  return _8;

}



;; Function d2 (d2, funcdef_no=1, decl_uid=4466, cgraph_uid=3, symbol_order=2)

void d2 (double x)
{
  _Bool DCE_COND_LB_TEST.16;
  double DCE_COND_LB.15;

  <bb 2> [local count: 1073741824]:
  DCE_COND_LB_TEST.16_5 = x_2(D) u> 0.0;
  if (DCE_COND_LB_TEST.16_5 != 0)
    goto <bb 4>; [99.95%]
  else
    goto <bb 3>; [0.05%]

  <bb 3> [local count: 536864]:
  __builtin_log (x_2(D));

  <bb 4> [local count: 1073741824]:
  return;

}



;; Function d3 (d3, funcdef_no=2, decl_uid=4469, cgraph_uid=4, symbol_order=3)

void d3 (double x)
{
  _Bool DCE_COND_UB_TEST.21;
  double DCE_COND_UB.20;
  _Bool DCE_COND_LB_TEST.19;
  double DCE_COND_LB.18;

  <bb 2> [local count: 1073741824]:
  DCE_COND_UB_TEST.21_7 = x_2(D) u<= 1.0e+0;
  if (DCE_COND_UB_TEST.21_7 != 0)
    goto <bb 3>; [99.95%]
  else
    goto <bb 4>; [0.05%]

  <bb 3> [local count: 1073204960]:
  DCE_COND_LB_TEST.19_5 = x_2(D) u>= -1.0e+0;
  if (DCE_COND_LB_TEST.19_5 != 0)
    goto <bb 5>; [99.95%]
  else
    goto <bb 4>; [0.05%]

  <bb 4> [local count: 1073460]:
  __builtin_acos (x_2(D));

  <bb 5> [local count: 1073741824]:
  return;

}



;; Function d4 (d4, funcdef_no=3, decl_uid=4473, cgraph_uid=5, symbol_order=4)

double d4 (double x, double y)
{
  _Bool DCE_COND_LB_TEST.24;
  double DCE_COND_LB.23;
  double r;
  double _6;

  <bb 2> [local count: 1073741824]:
  DCE_COND_LB_TEST.24_8 = x_2(D) u>= 0.0;
  if (DCE_COND_LB_TEST.24_8 != 0)
    goto <bb 3>; [99.95%]
  else
    goto <bb 4>; [0.05%]

  <bb 3> [local count: 1073204960]:
  r_4 = .SQRT (x_2(D));
  goto <bb 5>; [100.00%]

  <bb 4> [local count: 536864]:
  r_9 = __builtin_sqrt (x_2(D));

  <bb 5> [local count: 1073741824]:
  # r_10 = PHI <r_9(4), r_4(3)>
  _6 = r_10 + y_5(D);
  return _6;

}



;; Function d5 (d5, funcdef_no=4, decl_uid=4477, cgraph_uid=6, symbol_order=5)

double d5 (double x)
{
  _Bool DCE_COND_LB_TEST.27;
  double DCE_COND_LB.26;
  double r;

  <bb 2> [local count: 1073741824]:
  DCE_COND_LB_TEST.27_7 = x_2(D) u>= 0.0;
  if (DCE_COND_LB_TEST.27_7 != 0)
    goto <bb 3>; [99.95%]
  else
    goto <bb 4>; [0.05%]

  <bb 3> [local count: 1073204960]:
  r_4 = .SQRT (x_2(D));
  goto <bb 5>; [100.00%]

  <bb 4> [local count: 536864]:
  r_8 = __builtin_sqrt (x_2(D));

  <bb 5> [local count: 1073741824]:
  # r_9 = PHI <r_8(4), r_4(3)>
  g = r_9;
  return r_9;

}



;; Function d6 (d6, funcdef_no=5, decl_uid=4481, cgraph_uid=7, symbol_order=6)

void d6 (double y)
{
  _Bool DCE_COND_UB_TEST.30;
  double DCE_COND_UB.29;

  <bb 2> [local count: 1073741824]:
  DCE_COND_UB_TEST.30_5 = y_2(D) u< 1.27e+2;
  if (DCE_COND_UB_TEST.30_5 != 0)
    goto <bb 4>; [99.95%]
  else
    goto <bb 3>; [0.05%]

  <bb 3> [local count: 536864]:
  __builtin_pow (2.0e+0, y_2(D));

  <bb 4> [local count: 1073741824]:
  return;

}



;; Function d7 (d7, funcdef_no=6, decl_uid=4485, cgraph_uid=8, symbol_order=7)

void d7 (int i, double y)
{
  int DCE_COND1.34;
  _Bool DCE_COND_UB_TEST.33;
  double DCE_COND_UB.32;
  double _1;

  <bb 2> [local count: 1073741824]:
  _1 = (double) i_2(D);
  if (i_2(D) > 0)
    goto <bb 3>; [99.95%]
  else
    goto <bb 4>; [0.05%]

  <bb 3> [local count: 1073204960]:
  DCE_COND_UB_TEST.33_7 = y_4(D) u<= 3.2e+1;
  if (DCE_COND_UB_TEST.33_7 != 0)
    goto <bb 5>; [99.95%]
  else
    goto <bb 4>; [0.05%]

  <bb 4> [local count: 1073460]:
  __builtin_pow (_1, y_4(D));

  <bb 5> [local count: 1073741824]:
  return;

}



;; Function d8 (d8, funcdef_no=7, decl_uid=4488, cgraph_uid=9, symbol_order=8)

float d8 (float x)
{
  _Bool DCE_COND_LB_TEST.37;
  float DCE_COND_LB.36;
  float _4;
  float _7;
  float _8;

  <bb 2> [local count: 1073741824]:
  DCE_COND_LB_TEST.37_6 = x_2(D) u>= 0.0;
  if (DCE_COND_LB_TEST.37_6 != 0)
    goto <bb 3>; [99.95%]
  else
    goto <bb 4>; [0.05%]

  <bb 3> [local count: 1073204960]:
  _4 = .SQRT (x_2(D));
  goto <bb 5>; [100.00%]

  <bb 4> [local count: 536864]:
  _7 = __builtin_sqrtf (x_2(D));

  <bb 5> [local count: 1073741824]:
  # _8 = PHI <_7(4), _4(3)>
  return _8;

}



;; Function d9 (d9, funcdef_no=8, decl_uid=4491, cgraph_uid=10, symbol_order=9)

void d9 (float x)
{
  _Bool DCE_COND_UB_TEST.40;
  float DCE_COND_UB.39;

  <bb 2> [local count: 1073741824]:
  DCE_COND_UB_TEST.40_5 = x_2(D) u< 8.8e+1;
  if (DCE_COND_UB_TEST.40_5 != 0)
    goto <bb 4>; [99.95%]
  else
    goto <bb 3>; [0.05%]

  <bb 3> [local count: 536864]:
  __builtin_expf (x_2(D));

  <bb 4> [local count: 1073741824]:
  return;

}



;; Function d10 (d10, funcdef_no=9, decl_uid=4494, cgraph_uid=11, symbol_order=10)

void d10 (double x)
{
  _Bool DCE_COND_UB_TEST.45;
  double DCE_COND_UB.44;
  _Bool DCE_COND_LB_TEST.43;
  double DCE_COND_LB.42;

  <bb 2> [local count: 1073741824]:
  DCE_COND_UB_TEST.45_7 = x_2(D) u< 7.1e+2;
  if (DCE_COND_UB_TEST.45_7 != 0)
    goto <bb 3>; [99.95%]
  else
    goto <bb 4>; [0.05%]

  <bb 3> [local count: 1073204960]:
  DCE_COND_LB_TEST.43_5 = x_2(D) u> -7.1e+2;
  if (DCE_COND_LB_TEST.43_5 != 0)
    goto <bb 5>; [99.95%]
  else
    goto <bb 4>; [0.05%]

  <bb 4> [local count: 1073460]:
  __builtin_cosh (x_2(D));

  <bb 5> [local count: 1073741824]:
  return;

}



;; Function d11 (d11, funcdef_no=10, decl_uid=4498, cgraph_uid=12, symbol_order=11)

void d11 (unsigned char c, double y)
{
  unsigned char DCE_COND1.49;
  _Bool DCE_COND_UB_TEST.48;
  double DCE_COND_UB.47;
  double _1;

  <bb 2> [local count: 1073741824]:
  _1 = (double) c_2(D);
  if (c_2(D) != 0)
    goto <bb 3>; [99.95%]
  else
    goto <bb 4>; [0.05%]

  <bb 3> [local count: 1073204960]:
  DCE_COND_UB_TEST.48_7 = y_4(D) u<= 1.28e+2;
  if (DCE_COND_UB_TEST.48_7 != 0)
    goto <bb 5>; [99.95%]
  else
    goto <bb 4>; [0.05%]

  <bb 4> [local count: 1073460]:
  __builtin_pow (_1, y_4(D));

  <bb 5> [local count: 1073741824]:
  return;

}


