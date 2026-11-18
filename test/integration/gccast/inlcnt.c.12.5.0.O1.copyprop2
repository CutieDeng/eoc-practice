
;; Function once_in_branch (once_in_branch, funcdef_no=2, decl_uid=3628, cgraph_uid=3, symbol_order=2)

int once_in_branch (const int * p, int n, int k)
{
  int c;
  int i;
  int _2;
  int _7;
  long unsigned int _9;
  long unsigned int _10;
  const int * _11;
  int _12;

  <bb 2> [local count: 1073741824]:
  if (k_3(D) > 3)
    goto <bb 3>; [34.00%]
  else
    goto <bb 8>; [66.00%]

  <bb 3> [local count: 365072224]:
  if (n_6(D) > 0)
    goto <bb 4>; [89.00%]
  else
    goto <bb 7>; [11.00%]

  <bb 4> [local count: 2953766246]:
  # i_18 = PHI <i_15(6), 0(3)>
  # c_19 = PHI <c_16(6), 0(3)>
  _9 = (long unsigned int) i_18;
  _10 = _9 * 4;
  _11 = p_5(D) + _10;
  _12 = *_11;
  if (_12 > 0)
    goto <bb 5>; [59.00%]
  else
    goto <bb 6>; [41.00%]

  <bb 5> [local count: 1742722097]:
  c_14 = c_19 + 1;

  <bb 6> [local count: 2953766253]:
  # c_16 = PHI <c_19(4), c_14(5)>
  i_15 = i_18 + 1;
  if (n_6(D) > i_15)
    goto <bb 4>; [89.00%]
  else
    goto <bb 7>; [11.00%]

  <bb 7> [local count: 365072230]:
  # c_20 = PHI <c_16(6), 0(3)>
  _7 = k_3(D) + c_20;

  <bb 8> [local count: 1073741833]:
  # _2 = PHI <_7(7), k_3(D)(2)>
  return _2;

}



;; Function once_in_loop (once_in_loop, funcdef_no=3, decl_uid=3633, cgraph_uid=4, symbol_order=3)

int once_in_loop (const int * p, int n, int m)
{
  int c;
  int i;
  int j;
  int t;
  long unsigned int _1;
  long unsigned int _2;
  const int * _3;
  int _4;
  long unsigned int _17;
  long unsigned int _18;
  const int * _19;
  int _20;

  <bb 2> [local count: 118111600]:
  if (m_10(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 9>; [11.00%]

  <bb 3> [local count: 955630256]:
  # t_28 = PHI <t_5(8), 0(2)>
  # j_30 = PHI <j_15(8), 0(2)>
  _1 = (long unsigned int) j_30;
  _2 = _1 * 4;
  _3 = p_11(D) + _2;
  _4 = *_3;
  if (_4 != 0)
    goto <bb 4>; [50.00%]
  else
    goto <bb 8>; [50.00%]

  <bb 4> [local count: 477815128]:
  if (n_12(D) > 0)
    goto <bb 5>; [94.50%]
  else
    goto <bb 7>; [5.50%]

  <bb 5> [local count: 4220942309]:
  # i_33 = PHI <i_23(6), 0(4)>
  # c_34 = PHI <c_22(6), 0(4)>
  _17 = (long unsigned int) i_33;
  _18 = _17 * 4;
  _19 = p_11(D) + _18;
  _20 = *_19;
  if (j_30 < _20)
    goto <bb 7>; [5.50%]
  else
    goto <bb 6>; [94.50%]

  <bb 6> [local count: 3988790480]:
  c_22 = _20 + c_34;
  i_23 = i_33 + 1;
  if (n_12(D) > i_23)
    goto <bb 5>; [94.50%]
  else
    goto <bb 7>; [5.50%]

  <bb 7> [local count: 477815132]:
  # c_35 = PHI <c_34(5), c_22(6), 0(4)>
  t_14 = t_28 + c_35;

  <bb 8> [local count: 955630261]:
  # t_5 = PHI <t_28(3), t_14(7)>
  j_15 = j_30 + 1;
  if (m_10(D) > j_15)
    goto <bb 3>; [89.00%]
  else
    goto <bb 9>; [11.00%]

  <bb 9> [local count: 118111604]:
  # t_29 = PHI <t_5(8), 0(2)>
  return t_29;

}


