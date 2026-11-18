
;; Function f_err (f_err, funcdef_no=9, decl_uid=3655, cgraph_uid=10, symbol_order=9)

char * f_err (int e)
{
  char b[64];
  char * _4;

  <bb 2> [local count: 1073741824]:
  ext (e_2(D), &b, 64);
  _4 = use (&b, 0B);
  b ={v} {CLOBBER(eol)};
  return _4;

}



;; Function f_ts (f_ts, funcdef_no=10, decl_uid=3659, cgraph_uid=11, symbol_order=10)

int f_ts ()
{
  int gx.0_1;
  int _5;
  int _6;
  int _7;
  int _8;
  int _9;

  <bb 2> [local count: 1073741824]:
  gx.0_1 = gx;
  if (gx.0_1 == -1)
    goto <bb 3>; [34.00%]
  else
    goto <bb 4>; [66.00%]

  <bb 3> [local count: 365072224]:
  g1 = gx.0_1;
  goto <bb 5>; [100.00%]

  <bb 4> [local count: 708669601]:
  _5 = gx.0_1 + 1;
  g2 = _5;
  _6 = gx.0_1 ^ 5;
  g3 = _6;

  <bb 5> [local count: 1073741824]:
  _7 = gx.0_1 * 3;
  _8 = gx.0_1 >> 1;
  _9 = _7 + _8;
  return _9;

}



;; Function f_add (f_add, funcdef_no=11, decl_uid=3662, cgraph_uid=12, symbol_order=11)

int f_add (int x)
{
  int _4;
  int _5;
  int _6;

  <bb 2> [local count: 1073741824]:
  _4 = x_3(D) + 1;
  _6 = x_3(D) * 3;
  _5 = _4 + _6;
  return _5;

}



;; Function f_big (f_big, funcdef_no=12, decl_uid=3666, cgraph_uid=13, symbol_order=12)

int f_big (int * p, int n)
{
  int s;
  int i;
  int _5;
  long unsigned int _6;
  long unsigned int _7;
  int * _8;
  int _9;
  int _10;
  int _11;

  <bb 2> [local count: 118111600]:
  if (n_3(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 3> [local count: 955630225]:
  # i_17 = PHI <i_14(3), 0(2)>
  # s_18 = PHI <s_13(3), 0(2)>
  _6 = (long unsigned int) i_17;
  _7 = _6 * 4;
  _8 = p_2(D) + _7;
  _9 = *_8;
  _10 = _9 * _9;
  _11 = _9 + _10;
  s_13 = _11 + s_18;
  i_14 = i_17 + 1;
  if (n_3(D) > i_14)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 4> [local count: 118111600]:
  # s_19 = PHI <s_13(3), 0(2)>
  _5 = s_19 + 1;
  return _5;

}



;; Function f_big2 (f_big2, funcdef_no=13, decl_uid=3670, cgraph_uid=14, symbol_order=13)

int f_big2 (int * p, int n)
{
  int s;
  int i;
  int _1;
  int iftmp.1_2;
  long unsigned int _7;
  long unsigned int _8;
  int * _9;
  int _10;
  int _11;
  int _12;

  <bb 2> [local count: 236223200]:
  if (n_3(D) > 8)
    goto <bb 3>; [50.00%]
  else
    goto <bb 5>; [50.00%]

  <bb 3> [local count: 118111600]:
  _1 = n_3(D) + -1;
  if (_1 > 0)
    goto <bb 4>; [89.00%]
  else
    goto <bb 5>; [11.00%]

  <bb 4> [local count: 955630225]:
  # i_18 = PHI <i_15(4), 0(3)>
  # s_19 = PHI <s_14(4), 0(3)>
  _7 = (long unsigned int) i_18;
  _8 = _7 * 4;
  _9 = p_5(D) + _8;
  _10 = *_9;
  _11 = _10 * _10;
  _12 = _10 + _11;
  s_14 = _12 + s_19;
  i_15 = i_18 + 1;
  if (_1 > i_15)
    goto <bb 4>; [89.00%]
  else
    goto <bb 5>; [11.00%]

  <bb 5> [local count: 236223200]:
  # iftmp.1_2 = PHI <s_14(4), n_3(D)(2), 0(3)>
  return iftmp.1_2;

}



;; Function f_twice (f_twice, funcdef_no=14, decl_uid=3673, cgraph_uid=15, symbol_order=14)

int f_twice (int x)
{
  int _3;
  int _4;

  <bb 2> [local count: 1073741824]:
  _3 = x_2(D) + 2;
  _4 = _3 * 2;
  return _4;

}



;; Function f_put (f_put, funcdef_no=15, decl_uid=3677, cgraph_uid=16, symbol_order=15)

void f_put (int * p, int n)
{
  int _1;

  <bb 2> [local count: 1073741824]:
  *p_3(D) = n_4(D);
  _1 = n_4(D) + 1;
  MEM[(int *)p_3(D) + 4B] = _1;
  return;

}



;; Function f_logged (f_logged, funcdef_no=16, decl_uid=3680, cgraph_uid=17, symbol_order=16)

int f_logged ()
{
  int gx.2_1;
  int _6;
  int _7;
  int _8;
  int _9;
  int _10;
  int _11;

  <bb 2> [local count: 1073741824]:
  gx.2_1 = gx;
  gsink = gx.2_1;
  _6 = gx.2_1 * 4;
  _7 = _6 + -3;
  _8 = gx.2_1 >> 3;
  _9 = _7 ^ _8;
  _10 = gx.2_1 & 3;
  _11 = _9 + _10;
  return _11;

}


