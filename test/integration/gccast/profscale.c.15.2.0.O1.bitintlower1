
;; Function outer (outer, funcdef_no=1, decl_uid=4485, cgraph_uid=2, symbol_order=1)

int outer (void * p, int m, int n)
{
  int s;
  int i;
  int j;
  int k;
  int _14;

  <bb 2> [local count: 858119]:
  if (n_7(D) > 0)
    goto <bb 7>; [94.50%]
  else
    goto <bb 8>; [5.50%]

  <bb 3> [local count: 119292720]:
  # i_35 = PHI <i_19(5), 0(7)>
  # s_36 = PHI <s_34(5), 0(7)>
  init (p_8(D));

  <bb 4> [local count: 954449104]:
  # j_32 = PHI <j_17(4), 0(3)>
  # s_33 = PHI <s_16(4), s_36(3)>
  _14 = get (j_32);
  s_16 = _14 + s_33;
  j_17 = j_32 + 1;
  if (j_17 <= 7)
    goto <bb 4>; [87.50%]
  else
    goto <bb 5>; [12.50%]

  <bb 5> [local count: 119292720]:
  # s_34 = PHI <s_16(4)>
  put (s_34);
  i_19 = i_35 + 1;
  if (m_9(D) > i_19)
    goto <bb 3>; [89.00%]
  else
    goto <bb 6>; [11.00%]

  <bb 6> [local count: 14744044]:
  k_12 = k_29 + 1;
  if (n_7(D) > k_12)
    goto <bb 7>; [94.50%]
  else
    goto <bb 8>; [5.50%]

  <bb 7> [local count: 14744044]:
  # k_29 = PHI <k_12(6), 0(2)>
  if (m_9(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 6>; [11.00%]

  <bb 8> [local count: 858119]:
  return 0;

}



;; Function flat (flat, funcdef_no=2, decl_uid=4494, cgraph_uid=3, symbol_order=2)

int flat (int n)
{
  int i;
  int s;
  int _7;

  <bb 2> [local count: 118111600]:
  if (n_5(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 3> [local count: 955630224]:
  # s_13 = PHI <s_8(3), 0(2)>
  # i_15 = PHI <i_9(3), 0(2)>
  _7 = get (i_15);
  s_8 = s_13 + _7;
  i_9 = i_15 + 1;
  if (n_5(D) > i_9)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 4> [local count: 118111600]:
  # s_14 = PHI <s_8(3), 0(2)>
  return s_14;

}


