
;; Function cold_branch (cold_branch, funcdef_no=3, decl_uid=4626, cgraph_uid=4, symbol_order=3)

int cold_branch (int x)
{
  int _5;

  <bb 2> [local count: 1073741824]:
  if (x_2(D) > 10)
    goto <bb 3>; [0.00%]
  else
    goto <bb 4>; [100.00%]

  <bb 3> [count: 0]:
  report (x_2(D));

  <bb 4> [local count: 1073741824]:
  _5 = x_2(D) + 1;
  return _5;

}



;; Function abort_branch (abort_branch, funcdef_no=4, decl_uid=4629, cgraph_uid=5, symbol_order=4)

int abort_branch (int x)
{
  int _2;

  <bb 2> [local count: 1073741824]:
  if (x_1(D) < 0)
    goto <bb 3>; [0.04%]
  else
    goto <bb 4>; [99.96%]

  <bb 3> [local count: 429496]:
  put (x_1(D));
  abort ();

  <bb 4> [local count: 1073312329]:
  _2 = x_1(D) * 2;
  return _2;

}



;; Function nested_always (nested_always, funcdef_no=5, decl_uid=4633, cgraph_uid=6, symbol_order=5)

int nested_always (int n, int m)
{
  int j;
  int i;
  int s;
  int _1;
  int _13;

  <bb 2> [local count: 14598063]:
  if (n_9(D) > 0)
    goto <bb 5>; [89.00%]
  else
    goto <bb 6>; [11.00%]

  <bb 3> [local count: 955630225]:
  # s_22 = PHI <s_14(3), s_25(5)>
  # j_27 = PHI <j_15(3), 0(5)>
  _1 = i_26 + j_27;
  _13 = get (_1);
  s_14 = s_22 + _13;
  j_15 = j_27 + 1;
  if (m_10(D) > j_15)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 4> [local count: 118111600]:
  # s_23 = PHI <s_14(3), s_25(5)>
  i_11 = i_26 + 1;
  if (n_9(D) > i_11)
    goto <bb 5>; [89.00%]
  else
    goto <bb 6>; [11.00%]

  <bb 5> [local count: 118111600]:
  # s_25 = PHI <s_23(4), 0(2)>
  # i_26 = PHI <i_11(4), 0(2)>
  if (m_10(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 6> [local count: 14598063]:
  # s_24 = PHI <s_23(4), 0(2)>
  return s_24;

}



;; Function nested_guarded (nested_guarded, funcdef_no=6, decl_uid=4648, cgraph_uid=7, symbol_order=6)

int nested_guarded (int n, int m)
{
  int j;
  int i;
  int s;
  int _1;
  int _15;

  <bb 2> [local count: 54066899]:
  if (n_11(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 7>; [11.00%]

  <bb 3> [local count: 437450365]:
  # s_27 = PHI <s_3(6), 0(2)>
  # i_29 = PHI <i_19(6), 0(2)>
  _1 = get (i_29);
  if (_1 != 0)
    goto <bb 4>; [27.00%]
  else
    goto <bb 6>; [73.00%]

  <bb 4> [local count: 118111600]:
  # s_23 = PHI <s_27(3)>
  if (m_13(D) > 0)
    goto <bb 5>; [89.00%]
  else
    goto <bb 6>; [11.00%]

  <bb 5> [local count: 955630225]:
  # s_26 = PHI <s_16(5), s_23(4)>
  # j_30 = PHI <j_17(5), 0(4)>
  _15 = get (j_30);
  s_16 = s_26 + _15;
  j_17 = j_30 + 1;
  if (m_13(D) > j_17)
    goto <bb 5>; [89.00%]
  else
    goto <bb 6>; [11.00%]

  <bb 6> [local count: 437450365]:
  # s_3 = PHI <s_27(3), s_16(5), s_23(4)>
  put (i_29);
  i_19 = i_29 + 1;
  if (n_11(D) > i_19)
    goto <bb 3>; [89.00%]
  else
    goto <bb 7>; [11.00%]

  <bb 7> [local count: 54066899]:
  # s_28 = PHI <s_3(6), 0(2)>
  return s_28;

}



;; Function two_inner (two_inner, funcdef_no=7, decl_uid=4663, cgraph_uid=8, symbol_order=7)

int two_inner (int n, int m)
{
  int k;
  int r;
  int j;
  int i;
  int s;
  int _6;
  int _22;

  <bb 2> [local count: 44474257]:
  if (n_14(D) > 0)
    goto <bb 9>; [94.50%]
  else
    goto <bb 10>; [5.50%]

  <bb 3> [local count: 1034442873]:
  # j_37 = PHI <j_19(5), 0(9)>
  r_18 = get (j_37);
  if (r_18 < 0)
    goto <bb 10>; [3.66%]
  else
    goto <bb 4>; [96.34%]

  <bb 4> [local count: 996582263]:
  if (r_18 != 0)
    goto <bb 6>; [3.66%]
  else
    goto <bb 5>; [96.34%]

  <bb 5> [local count: 960107352]:
  j_19 = j_37 + 1;
  if (m_16(D) > j_19)
    goto <bb 3>; [96.34%]
  else
    goto <bb 6>; [3.66%]

  <bb 6> [local count: 75773864]:
  # s_15 = PHI <s_35(5), s_35(4), s_35(9)>
  # k_12 = PHI <0(5), 0(4), 0(9)>
  if (k_12 < m_16(D))
    goto <bb 7>; [89.00%]
  else
    goto <bb 8>; [11.00%]

  <bb 7> [local count: 613079450]:
  # s_33 = PHI <s_23(7), s_15(6)>
  # k_38 = PHI <k_24(7), k_12(6)>
  _22 = get (k_38);
  s_23 = s_33 + _22;
  k_24 = k_38 + 1;
  if (m_16(D) > k_24)
    goto <bb 7>; [89.00%]
  else
    goto <bb 8>; [11.00%]

  <bb 8> [local count: 75773864]:
  # s_34 = PHI <s_23(7), s_15(6)>
  i_20 = i_36 + 1;
  if (n_14(D) > i_20)
    goto <bb 9>; [94.50%]
  else
    goto <bb 10>; [5.50%]

  <bb 9> [local count: 113634474]:
  # s_35 = PHI <s_34(8), 0(2)>
  # i_36 = PHI <i_20(8), 0(2)>
  if (m_16(D) > 0)
    goto <bb 3>; [96.34%]
  else
    goto <bb 6>; [3.66%]

  <bb 10> [local count: 44474257]:
  # _6 = PHI <-1(3), s_34(8), 0(2)>
  return _6;

}


