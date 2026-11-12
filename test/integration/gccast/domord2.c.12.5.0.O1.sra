
;; Function d4 (d4, funcdef_no=0, decl_uid=3608, cgraph_uid=1, symbol_order=0)

int d4 (int n, int m)
{
  int k;
  int j;
  int i;
  int s;
  int _1;
  int _2;

  <bb 2> [local count: 14598063]:
  if (n_10(D) > 0)
    goto <bb 7>; [89.00%]
  else
    goto <bb 8>; [11.00%]

  <bb 3> [local count: 955630225]:
  # j_29 = PHI <j_14(3), 0(7)>
  # s_37 = PHI <_1(3), s_42(7)>
  _1 = j_29 + s_37;
  j_14 = j_29 + 1;
  if (m_11(D) > j_14)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 4> [local count: 118111600]:
  # s_38 = PHI <_1(3), s_42(7)>
  if (m_11(D) > 0)
    goto <bb 5>; [89.00%]
  else
    goto <bb 6>; [11.00%]

  <bb 5> [local count: 955630225]:
  # k_30 = PHI <k_13(5), 0(4)>
  # s_39 = PHI <_2(5), s_38(4)>
  _2 = k_30 + s_39;
  k_13 = k_30 + 1;
  if (m_11(D) > k_13)
    goto <bb 5>; [89.00%]
  else
    goto <bb 6>; [11.00%]

  <bb 6> [local count: 118111600]:
  # s_40 = PHI <_2(5), s_38(4)>
  i_12 = i_28 + 1;
  if (n_10(D) > i_12)
    goto <bb 7>; [89.00%]
  else
    goto <bb 8>; [11.00%]

  <bb 7> [local count: 118111600]:
  # i_28 = PHI <i_12(6), 0(2)>
  # s_42 = PHI <s_40(6), 0(2)>
  if (m_11(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 8> [local count: 14598063]:
  # s_41 = PHI <s_40(6), 0(2)>
  return s_41;

}


