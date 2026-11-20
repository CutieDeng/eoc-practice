
;; Function f_thread (f_thread, funcdef_no=0, decl_uid=3621, cgraph_uid=1, symbol_order=0)

int f_thread ()
{
  int i;
  void * sd;
  int ret;
  _Bool _1;
  _Bool _2;
  _Bool _3;
  int _4;
  int _7;

  <bb 2> [local count: 40982697]:
  ret_14 = recv ();
  if (ret_14 < 0)
    goto <bb 10>; [26.36%]
  else
    goto <bb 3>; [73.64%]

  <bb 3> [local count: 30179658]:
  # ret_23 = PHI <ret_14(2)>
  if (ret_23 >= 0)
    goto <bb 4>; [96.34%]
  else
    goto <bb 10>; [3.66%]

  <bb 4> [local count: 274732929]:
  ret_16 = recv ();
  _1 = ret_16 == -35;
  _2 = ret_16 == -541478725;
  _3 = _1 | _2;
  if (_3 != 0)
    goto <bb 10>; [3.66%]
  else
    goto <bb 5>; [96.34%]

  <bb 5> [local count: 264677704]:
  if (ret_16 < 0)
    goto <bb 10>; [3.66%]
  else
    goto <bb 6>; [96.34%]

  <bb 6> [local count: 254990499]:
  sd_18 = side ();
  if (sd_18 != 0B)
    goto <bb 8>; [46.32%]
  else
    goto <bb 9>; [53.68%]

  <bb 7> [local count: 955630225]:
  show (sd_18, i_6);
  i_21 = i_6 + 1;

  <bb 8> [local count: 1073741824]:
  # i_6 = PHI <0(6), i_21(7)>
  _4 = count (sd_18);
  if (_4 > i_6)
    goto <bb 7>; [89.00%]
  else
    goto <bb 9>; [11.00%]

  <bb 9> [local count: 254990499]:
  unref ();
  if (ret_16 >= 0)
    goto <bb 4>; [96.34%]
  else
    goto <bb 10>; [3.66%]

  <bb 10> [local count: 40982697]:
  # _7 = PHI <ret_14(2), ret_16(5), 0(9), 0(4), 0(3)>
  return _7;

}



;; Function f_ch (f_ch, funcdef_no=1, decl_uid=3638, cgraph_uid=2, symbol_order=1)

void f_ch (struct pic * p, int n)
{
  int x;
  int y;
  int x;
  int y;
  int i;
  int _1;
  int _2;
  int _3;
  int _4;
  int _5;
  int _6;
  int _31;
  int _32;
  int _35;
  int _36;
  int _39;
  int _42;

  <bb 2> [local count: 1804255]:
  if (n_18(D) > 0)
    goto <bb 11>; [89.00%]
  else
    goto <bb 12>; [11.00%]

  <bb 3> [local count: 955630226]:
  # x_45 = PHI <x_26(3), 0(5)>
  work (x_45, y_44);
  x_26 = x_45 + 1;
  _1 = p_19(D)->w;
  if (_1 > x_26)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 4> [local count: 118111600]:
  y_24 = y_44 + 1;
  _2 = p_19(D)->h;
  if (_2 > y_24)
    goto <bb 5>; [89.00%]
  else
    goto <bb 6>; [11.00%]

  <bb 5> [local count: 118111600]:
  # y_44 = PHI <y_24(4), 0(11)>
  _42 = p_19(D)->w;
  if (_42 > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 6> [local count: 14598063]:
  _31 = p_19(D)->h;
  _32 = _31 / 2;
  if (_31 > 1)
    goto <bb 9>; [89.00%]
  else
    goto <bb 10>; [11.00%]

  <bb 7> [local count: 955630226]:
  # x_47 = PHI <x_23(7), 0(9)>
  work (y_46, x_47);
  x_23 = x_47 + 1;
  _3 = p_19(D)->w;
  _4 = _3 / 2;
  if (_4 > x_23)
    goto <bb 7>; [89.00%]
  else
    goto <bb 8>; [11.00%]

  <bb 8> [local count: 118111600]:
  y_21 = y_46 + 1;
  _5 = p_19(D)->h;
  _6 = _5 / 2;
  if (_6 > y_21)
    goto <bb 9>; [89.00%]
  else
    goto <bb 10>; [11.00%]

  <bb 9> [local count: 118111600]:
  # y_46 = PHI <y_21(8), 0(6)>
  _35 = p_19(D)->w;
  _36 = _35 / 2;
  if (_35 > 1)
    goto <bb 7>; [89.00%]
  else
    goto <bb 8>; [11.00%]

  <bb 10> [local count: 14598063]:
  i_20 = i_43 + 1;
  if (n_18(D) > i_20)
    goto <bb 11>; [89.00%]
  else
    goto <bb 12>; [11.00%]

  <bb 11> [local count: 14598063]:
  # i_43 = PHI <i_20(10), 0(2)>
  _39 = p_19(D)->h;
  if (_39 > 0)
    goto <bb 5>; [89.00%]
  else
    goto <bb 6>; [11.00%]

  <bb 12> [local count: 1804255]:
  return;

}


