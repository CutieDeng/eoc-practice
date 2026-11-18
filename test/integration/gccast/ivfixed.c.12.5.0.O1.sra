
;; Function sum_g (sum_g, funcdef_no=0, decl_uid=3608, cgraph_uid=1, symbol_order=2)

long int sum_g (int n)
{
  int i;
  long int t;
  int _1;
  long int _2;

  <bb 2> [local count: 118111600]:
  if (n_5(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 3> [local count: 955630225]:
  # t_11 = PHI <t_7(3), 0(2)>
  # i_13 = PHI <i_8(3), 0(2)>
  _1 = g[i_13];
  _2 = (long int) _1;
  t_7 = _2 + t_11;
  i_8 = i_13 + 1;
  if (n_5(D) > i_8)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 4> [local count: 118111600]:
  # t_12 = PHI <t_7(3), 0(2)>
  return t_12;

}



;; Function fill_s (fill_s, funcdef_no=1, decl_uid=3617, cgraph_uid=2, symbol_order=3)

void fill_s (int n)
{
  int i;
  int _1;

  <bb 2> [local count: 118111600]:
  if (n_5(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 3> [local count: 955630225]:
  # i_10 = PHI <i_7(3), 0(2)>
  _1 = i_10 + 2;
  s[_1] = i_10;
  i_7 = i_10 + 1;
  if (n_5(D) > i_7)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 4> [local count: 118111600]:
  return;

}



;; Function pairs_e (pairs_e, funcdef_no=2, decl_uid=3625, cgraph_uid=3, symbol_order=4)

long int pairs_e (int n)
{
  int i;
  long int t;
  int _1;
  int _2;
  int _3;
  int _4;
  long int _5;

  <bb 2> [local count: 118111600]:
  if (n_8(D) > 1)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 3> [local count: 955630225]:
  # t_14 = PHI <t_10(3), 0(2)>
  # i_16 = PHI <i_11(3), 1(2)>
  _1 = e[i_16];
  _2 = i_16 + -1;
  _3 = e[_2];
  _4 = _1 + _3;
  _5 = (long int) _4;
  t_10 = _5 + t_14;
  i_11 = i_16 + 1;
  if (n_8(D) > i_11)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 4> [local count: 118111600]:
  # t_15 = PHI <t_10(3), 0(2)>
  return t_15;

}



;; Function get_s (get_s, funcdef_no=3, decl_uid=3634, cgraph_uid=4, symbol_order=5)

int get_s (int k)
{
  int _3;

  <bb 2> [local count: 1073741824]:
  _3 = s[k_2(D)];
  return _3;

}


