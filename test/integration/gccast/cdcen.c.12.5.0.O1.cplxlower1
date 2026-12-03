
;; Function e1 (e1, funcdef_no=0, decl_uid=3605, cgraph_uid=1, symbol_order=0)

_Float16 e1 (_Float16 x)
{
  _Float16 _4;

  <bb 2> [local count: 1073741824]:
  _4 = .SQRT (x_2(D));
  if (_4 == _4)
    goto <bb 3>; [99.95%]
  else
    goto <bb 4>; [0.05%]

  <bb 4> [local count: 536864]:
  __builtin_sqrtf16 (x_2(D));

  <bb 3> [local count: 1073741824]:
  return _4;

}



;; Function e2 (e2, funcdef_no=1, decl_uid=3609, cgraph_uid=2, symbol_order=1)

_Float16 e2 (_Float16 x, int c)
{
  _Float16 r;

  <bb 2> [local count: 1073741824]:
  r_5 = .SQRT (x_3(D));
  if (r_5 == r_5)
    goto <bb 5>; [99.95%]
  else
    goto <bb 6>; [0.05%]

  <bb 6> [local count: 536864]:
  __builtin_sqrtf16 (x_3(D));

  <bb 5> [local count: 1073741824]:
  if (c_6(D) != 0)
    goto <bb 3>; [50.00%]
  else
    goto <bb 4>; [50.00%]

  <bb 3> [local count: 536870913]:
  r_7 = x_3(D) + r_5;

  <bb 4> [local count: 1073741824]:
  # r_1 = PHI <r_5(5), r_7(3)>
  return r_1;

}



;; Function e3 (e3, funcdef_no=2, decl_uid=3613, cgraph_uid=3, symbol_order=2)

void e3 (_Float16 x)
{
  <bb 2> [local count: 1073741824]:
  __builtin_sqrtf16 (x_2(D));
  return;

}



;; Function e4 (e4, funcdef_no=3, decl_uid=3616, cgraph_uid=4, symbol_order=3)

_Float32 e4 (_Float32 x)
{
  _Bool DCE_COND_LB_TEST.13;
  _Float32 DCE_COND_LB.12;
  _Float32 _4;
  _Float32 _7;
  _Float32 _8;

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
  _7 = __builtin_sqrtf32 (x_2(D));

  <bb 5> [local count: 1073741824]:
  # _8 = PHI <_7(4), _4(3)>
  return _8;

}



;; Function e5 (e5, funcdef_no=4, decl_uid=3619, cgraph_uid=5, symbol_order=4)

_Float64 e5 (_Float64 x)
{
  _Bool DCE_COND_LB_TEST.16;
  _Float64 DCE_COND_LB.15;
  _Float64 _4;
  _Float64 _7;
  _Float64 _8;

  <bb 2> [local count: 1073741824]:
  DCE_COND_LB_TEST.16_6 = x_2(D) u>= 0.0;
  if (DCE_COND_LB_TEST.16_6 != 0)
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



;; Function e6 (e6, funcdef_no=5, decl_uid=3622, cgraph_uid=6, symbol_order=5)

_Float32x e6 (_Float32x x)
{
  _Bool DCE_COND_LB_TEST.19;
  _Float32x DCE_COND_LB.18;
  _Float32x _4;
  _Float32x _7;
  _Float32x _8;

  <bb 2> [local count: 1073741824]:
  DCE_COND_LB_TEST.19_6 = x_2(D) u>= 0.0;
  if (DCE_COND_LB_TEST.19_6 != 0)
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



;; Function e7 (e7, funcdef_no=6, decl_uid=3625, cgraph_uid=7, symbol_order=6)

void e7 (_Float32 x)
{
  _Bool DCE_COND_LB_TEST.22;
  _Float32 DCE_COND_LB.21;

  <bb 2> [local count: 1073741824]:
  DCE_COND_LB_TEST.22_5 = x_2(D) u>= 0.0;
  if (DCE_COND_LB_TEST.22_5 != 0)
    goto <bb 4>; [99.95%]
  else
    goto <bb 3>; [0.05%]

  <bb 3> [local count: 536864]:
  __builtin_sqrtf32 (x_2(D));

  <bb 4> [local count: 1073741824]:
  return;

}



;; Function e8 (e8, funcdef_no=7, decl_uid=3629, cgraph_uid=8, symbol_order=7)

_Float16 e8 (_Float16 x, _Float16 * p)
{
  _Float16 r;
  _Float16 _7;

  <bb 2> [local count: 1073741824]:
  r_4 = .SQRT (x_2(D));
  if (r_4 == r_4)
    goto <bb 3>; [99.95%]
  else
    goto <bb 4>; [0.05%]

  <bb 4> [local count: 536864]:
  __builtin_sqrtf16 (x_2(D));

  <bb 3> [local count: 1073741824]:
  *p_5(D) = x_2(D);
  _7 = r_4 * r_4;
  return _7;

}


