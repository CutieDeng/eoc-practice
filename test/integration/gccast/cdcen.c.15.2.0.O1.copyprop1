
;; Function e1 (e1, funcdef_no=0, decl_uid=4462, cgraph_uid=1, symbol_order=0)

_Float16 e1 (_Float16 x)
{
  _Float16 _4;

  <bb 2> [local count: 1073741824]:
  _4 = __builtin_sqrtf16 (x_2(D));
  return _4;

}



;; Function e2 (e2, funcdef_no=1, decl_uid=4466, cgraph_uid=2, symbol_order=1)

_Float16 e2 (_Float16 x, int c)
{
  _Float16 r;
  float _1;
  float _2;
  float _3;

  <bb 2> [local count: 1073741824]:
  r_8 = __builtin_sqrtf16 (x_6(D));
  if (c_9(D) != 0)
    goto <bb 3>; [50.00%]
  else
    goto <bb 4>; [50.00%]

  <bb 3> [local count: 536870912]:
  _1 = (float) r_8;
  _2 = (float) x_6(D);
  _3 = _1 + _2;
  r_10 = (_Float16) _3;

  <bb 4> [local count: 1073741824]:
  # r_4 = PHI <r_8(2), r_10(3)>
  return r_4;

}



;; Function e3 (e3, funcdef_no=2, decl_uid=4470, cgraph_uid=3, symbol_order=2)

void e3 (_Float16 x)
{
  <bb 2> [local count: 1073741824]:
  __builtin_sqrtf16 (x_2(D));
  return;

}



;; Function e4 (e4, funcdef_no=3, decl_uid=4473, cgraph_uid=4, symbol_order=3)

_Float32 e4 (_Float32 x)
{
  _Bool DCE_COND_LB_TEST.21;
  _Float32 DCE_COND_LB.20;
  _Float32 _4;
  _Float32 _7;
  _Float32 _8;

  <bb 2> [local count: 1073741824]:
  DCE_COND_LB_TEST.21_6 = x_2(D) u>= 0.0;
  if (DCE_COND_LB_TEST.21_6 != 0)
    goto <bb 3>; [99.95%]
  else
    goto <bb 4>; [0.05%]

  <bb 3> [local count: 1073204960]:
  _4 = .SQRT (x_2(D));
  goto <bb 5>; [100.00%]

  <bb 4> [local count: 536864]:
  _7 = __builtin_sqrtf32 (x_2(D));

  <bb 5> [local count: 1073741824]:
  # _8 = PHI <_7(4), _4(3)>
  return _8;

}



;; Function e5 (e5, funcdef_no=4, decl_uid=4476, cgraph_uid=5, symbol_order=4)

_Float64 e5 (_Float64 x)
{
  _Bool DCE_COND_LB_TEST.24;
  _Float64 DCE_COND_LB.23;
  _Float64 _4;
  _Float64 _7;
  _Float64 _8;

  <bb 2> [local count: 1073741824]:
  DCE_COND_LB_TEST.24_6 = x_2(D) u>= 0.0;
  if (DCE_COND_LB_TEST.24_6 != 0)
    goto <bb 3>; [99.95%]
  else
    goto <bb 4>; [0.05%]

  <bb 3> [local count: 1073204960]:
  _4 = .SQRT (x_2(D));
  goto <bb 5>; [100.00%]

  <bb 4> [local count: 536864]:
  _7 = __builtin_sqrtf64 (x_2(D));

  <bb 5> [local count: 1073741824]:
  # _8 = PHI <_7(4), _4(3)>
  return _8;

}



;; Function e6 (e6, funcdef_no=5, decl_uid=4479, cgraph_uid=6, symbol_order=5)

_Float32x e6 (_Float32x x)
{
  _Bool DCE_COND_LB_TEST.27;
  _Float32x DCE_COND_LB.26;
  _Float32x _4;
  _Float32x _7;
  _Float32x _8;

  <bb 2> [local count: 1073741824]:
  DCE_COND_LB_TEST.27_6 = x_2(D) u>= 0.0;
  if (DCE_COND_LB_TEST.27_6 != 0)
    goto <bb 3>; [99.95%]
  else
    goto <bb 4>; [0.05%]

  <bb 3> [local count: 1073204960]:
  _4 = .SQRT (x_2(D));
  goto <bb 5>; [100.00%]

  <bb 4> [local count: 536864]:
  _7 = __builtin_sqrtf32x (x_2(D));

  <bb 5> [local count: 1073741824]:
  # _8 = PHI <_7(4), _4(3)>
  return _8;

}



;; Function e7 (e7, funcdef_no=6, decl_uid=4482, cgraph_uid=7, symbol_order=6)

void e7 (_Float32 x)
{
  _Bool DCE_COND_LB_TEST.30;
  _Float32 DCE_COND_LB.29;

  <bb 2> [local count: 1073741824]:
  DCE_COND_LB_TEST.30_5 = x_2(D) u>= 0.0;
  if (DCE_COND_LB_TEST.30_5 != 0)
    goto <bb 4>; [99.95%]
  else
    goto <bb 3>; [0.05%]

  <bb 3> [local count: 536864]:
  __builtin_sqrtf32 (x_2(D));

  <bb 4> [local count: 1073741824]:
  return;

}



;; Function e8 (e8, funcdef_no=7, decl_uid=4486, cgraph_uid=8, symbol_order=7)

_Float16 e8 (_Float16 x, _Float16 * p)
{
  _Float16 r;
  float _1;
  float _2;
  _Float16 _9;

  <bb 2> [local count: 1073741824]:
  r_6 = __builtin_sqrtf16 (x_4(D));
  *p_7(D) = x_4(D);
  _1 = (float) r_6;
  _2 = _1 * _1;
  _9 = (_Float16) _2;
  return _9;

}



;; Function e9 (e9, funcdef_no=8, decl_uid=4490, cgraph_uid=9, symbol_order=8)

void e9 (_Float32 x)
{
  _Bool DCE_COND_LB_TEST.34;
  _Float32 DCE_COND_LB.33;

  <bb 2> [local count: 1073741824]:
  DCE_COND_LB_TEST.34_5 = x_2(D) u> 0.0;
  if (DCE_COND_LB_TEST.34_5 != 0)
    goto <bb 4>; [99.95%]
  else
    goto <bb 3>; [0.05%]

  <bb 3> [local count: 536864]:
  __builtin_logf32 (x_2(D));

  <bb 4> [local count: 1073741824]:
  return;

}



;; Function e10 (e10, funcdef_no=9, decl_uid=4493, cgraph_uid=10, symbol_order=9)

void e10 (_Float64 x)
{
  _Bool DCE_COND_UB_TEST.37;
  _Float64 DCE_COND_UB.36;

  <bb 2> [local count: 1073741824]:
  DCE_COND_UB_TEST.37_5 = x_2(D) u< 7.09e+2;
  if (DCE_COND_UB_TEST.37_5 != 0)
    goto <bb 4>; [99.95%]
  else
    goto <bb 3>; [0.05%]

  <bb 3> [local count: 536864]:
  __builtin_expf64 (x_2(D));

  <bb 4> [local count: 1073741824]:
  return;

}



;; Function e11 (e11, funcdef_no=10, decl_uid=4496, cgraph_uid=11, symbol_order=10)

void e11 (_Float32x x)
{
  _Bool DCE_COND_UB_TEST.42;
  _Float32x DCE_COND_UB.41;
  _Bool DCE_COND_LB_TEST.40;
  _Float32x DCE_COND_LB.39;

  <bb 2> [local count: 1073741824]:
  DCE_COND_UB_TEST.42_7 = x_2(D) u<= 1.0e+0;
  if (DCE_COND_UB_TEST.42_7 != 0)
    goto <bb 3>; [99.95%]
  else
    goto <bb 4>; [0.05%]

  <bb 3> [local count: 1073204960]:
  DCE_COND_LB_TEST.40_5 = x_2(D) u>= -1.0e+0;
  if (DCE_COND_LB_TEST.40_5 != 0)
    goto <bb 5>; [99.95%]
  else
    goto <bb 4>; [0.05%]

  <bb 4> [local count: 1073460]:
  __builtin_acosf32x (x_2(D));

  <bb 5> [local count: 1073741824]:
  return;

}



;; Function e12 (e12, funcdef_no=11, decl_uid=4499, cgraph_uid=12, symbol_order=11)

void e12 (_Float32 x)
{
  _Bool DCE_COND_UB_TEST.47;
  _Float32 DCE_COND_UB.46;
  _Bool DCE_COND_LB_TEST.45;
  _Float32 DCE_COND_LB.44;

  <bb 2> [local count: 1073741824]:
  DCE_COND_UB_TEST.47_7 = x_2(D) u< 8.9e+1;
  if (DCE_COND_UB_TEST.47_7 != 0)
    goto <bb 3>; [99.95%]
  else
    goto <bb 4>; [0.05%]

  <bb 3> [local count: 1073204960]:
  DCE_COND_LB_TEST.45_5 = x_2(D) u> -8.9e+1;
  if (DCE_COND_LB_TEST.45_5 != 0)
    goto <bb 5>; [99.95%]
  else
    goto <bb 4>; [0.05%]

  <bb 4> [local count: 1073460]:
  __builtin_coshf32 (x_2(D));

  <bb 5> [local count: 1073741824]:
  return;

}



;; Function e13 (e13, funcdef_no=12, decl_uid=4502, cgraph_uid=13, symbol_order=12)

void e13 (_Float64 x)
{
  _Bool DCE_COND_LB_TEST.50;
  _Float64 DCE_COND_LB.49;

  <bb 2> [local count: 1073741824]:
  DCE_COND_LB_TEST.50_5 = x_2(D) u> -1.0e+0;
  if (DCE_COND_LB_TEST.50_5 != 0)
    goto <bb 4>; [99.95%]
  else
    goto <bb 3>; [0.05%]

  <bb 3> [local count: 536864]:
  __builtin_log1pf64 (x_2(D));

  <bb 4> [local count: 1073741824]:
  return;

}



;; Function e14 (e14, funcdef_no=13, decl_uid=4505, cgraph_uid=14, symbol_order=13)

void e14 (_Float32 x)
{
  _Bool DCE_COND_UB_TEST.53;
  _Float32 DCE_COND_UB.52;

  <bb 2> [local count: 1073741824]:
  DCE_COND_UB_TEST.53_5 = x_2(D) u< 1.28e+2;
  if (DCE_COND_UB_TEST.53_5 != 0)
    goto <bb 4>; [99.95%]
  else
    goto <bb 3>; [0.05%]

  <bb 3> [local count: 536864]:
  __builtin_exp2f32 (x_2(D));

  <bb 4> [local count: 1073741824]:
  return;

}



;; Function e15 (e15, funcdef_no=14, decl_uid=4508, cgraph_uid=15, symbol_order=14)

void e15 (_Float64 x)
{
  _Bool DCE_COND_UB_TEST.58;
  _Float64 DCE_COND_UB.57;
  _Bool DCE_COND_LB_TEST.56;
  _Float64 DCE_COND_LB.55;

  <bb 2> [local count: 1073741824]:
  DCE_COND_UB_TEST.58_7 = x_2(D) u< 7.1e+2;
  if (DCE_COND_UB_TEST.58_7 != 0)
    goto <bb 3>; [99.95%]
  else
    goto <bb 4>; [0.05%]

  <bb 3> [local count: 1073204960]:
  DCE_COND_LB_TEST.56_5 = x_2(D) u> -7.1e+2;
  if (DCE_COND_LB_TEST.56_5 != 0)
    goto <bb 5>; [99.95%]
  else
    goto <bb 4>; [0.05%]

  <bb 4> [local count: 1073460]:
  __builtin_sinhf64 (x_2(D));

  <bb 5> [local count: 1073741824]:
  return;

}



;; Function e16 (e16, funcdef_no=15, decl_uid=4511, cgraph_uid=16, symbol_order=15)

void e16 (_Float32 x)
{
  _Bool DCE_COND_UB_TEST.61;
  _Float32 DCE_COND_UB.60;

  <bb 2> [local count: 1073741824]:
  DCE_COND_UB_TEST.61_5 = x_2(D) u< 8.8e+1;
  if (DCE_COND_UB_TEST.61_5 != 0)
    goto <bb 4>; [99.95%]
  else
    goto <bb 3>; [0.05%]

  <bb 3> [local count: 536864]:
  __builtin_expm1f32 (x_2(D));

  <bb 4> [local count: 1073741824]:
  return;

}


