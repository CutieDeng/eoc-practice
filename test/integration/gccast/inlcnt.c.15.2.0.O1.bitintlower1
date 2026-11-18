
;; Function once_in_branch (once_in_branch, funcdef_no=2, decl_uid=4485, cgraph_uid=3, symbol_order=2)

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

  <bb 4> [local count: 2953766244]:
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

  <bb 5> [local count: 1742722096]:
  c_14 = c_19 + 1;

  <bb 6> [local count: 2953766250]:
  # c_16 = PHI <c_19(4), c_14(5)>
  i_15 = i_18 + 1;
  if (n_6(D) > i_15)
    goto <bb 4>; [89.00%]
  else
    goto <bb 7>; [11.00%]

  <bb 7> [local count: 365072230]:
  # c_20 = PHI <c_16(6), 0(3)>
  _7 = k_3(D) + c_20;

  <bb 8> [local count: 1073741824]:
  # _2 = PHI <_7(7), k_3(D)(2)>
  return _2;

}



;; Function once_in_loop (once_in_loop, funcdef_no=3, decl_uid=4490, cgraph_uid=4, symbol_order=3)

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
  long unsigned int _16;
  long unsigned int _17;
  const int * _18;
  int _19;

  <bb 2> [local count: 118111600]:
  if (m_9(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 9>; [11.00%]

  <bb 3> [local count: 955630224]:
  # t_26 = PHI <t_5(8), 0(2)>
  # j_28 = PHI <j_14(8), 0(2)>
  _1 = (long unsigned int) j_28;
  _2 = _1 * 4;
  _3 = p_10(D) + _2;
  _4 = *_3;
  if (_4 != 0)
    goto <bb 4>; [50.00%]
  else
    goto <bb 8>; [50.00%]

  <bb 4> [local count: 477815112]:
  if (n_11(D) > 0)
    goto <bb 5>; [94.50%]
  else
    goto <bb 7>; [5.50%]

  <bb 5> [local count: 4220942162]:
  # i_29 = PHI <i_22(6), 0(4)>
  # c_30 = PHI <c_21(6), 0(4)>
  _16 = (long unsigned int) i_29;
  _17 = _16 * 4;
  _18 = p_10(D) + _17;
  _19 = *_18;
  if (j_28 < _19)
    goto <bb 7>; [5.50%]
  else
    goto <bb 6>; [94.50%]

  <bb 6> [local count: 3988790349]:
  c_21 = _19 + c_30;
  i_22 = i_29 + 1;
  if (n_11(D) > i_22)
    goto <bb 5>; [94.50%]
  else
    goto <bb 7>; [5.50%]

  <bb 7> [local count: 477815116]:
  # c_31 = PHI <c_30(5), c_21(6), 0(4)>
  t_13 = t_26 + c_31;

  <bb 8> [local count: 955630224]:
  # t_5 = PHI <t_26(3), t_13(7)>
  j_14 = j_28 + 1;
  if (m_9(D) > j_14)
    goto <bb 3>; [89.00%]
  else
    goto <bb 9>; [11.00%]

  <bb 9> [local count: 118111600]:
  # t_27 = PHI <t_5(8), 0(2)>
  return t_27;

}


