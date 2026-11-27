
;; Function f (f, funcdef_no=0, decl_uid=3613, cgraph_uid=1, symbol_order=0)

void f (int n, int m, int c)
{
  int q;
  int j;
  int i;
  int iftmp.0_4;

  <bb 2> [local count: 118111600]:
  if (c_9(D) != 0)
    goto <bb 4>; [50.00%]
  else
    goto <bb 3>; [50.00%]

  <bb 3> [local count: 59055800]:

  <bb 4> [local count: 118111600]:
  # iftmp.0_4 = PHI <2(2), 1(3)>
  use (iftmp.0_4);
  if (iftmp.0_4 == 1)
    goto <bb 6>; [34.00%]
  else
    goto <bb 5>; [66.00%]

  <bb 5> [local count: 77953656]:
  if (m_12(D) > 0)
    goto <bb 8>; [89.00%]
  else
    goto <bb 9>; [11.00%]

  <bb 6> [local count: 40157944]:
  if (n_15(D) > 0)
    goto <bb 7>; [89.00%]
  else
    goto <bb 9>; [11.00%]

  <bb 7> [local count: 324914280]:
  # i_29 = PHI <i_17(7), 0(6)>
  use (i_29);
  i_17 = i_29 + 1;
  if (n_15(D) > i_17)
    goto <bb 7>; [89.00%]
  else
    goto <bb 9>; [11.00%]

  <bb 8> [local count: 630715945]:
  # j_30 = PHI <j_14(8), 0(5)>
  use2 (j_30);
  j_14 = j_30 + 1;
  if (m_12(D) > j_14)
    goto <bb 8>; [89.00%]
  else
    goto <bb 9>; [11.00%]

  <bb 9> [local count: 118111600]:
  q_19 = get ();
  if (q_19 != 0)
    goto <bb 10>; [89.00%]
  else
    goto <bb 11>; [11.00%]

  <bb 10> [local count: 955630225]:
  # q_31 = PHI <q_22(10), q_19(9)>
  use (q_31);
  q_22 = get ();
  if (q_22 != 0)
    goto <bb 10>; [89.00%]
  else
    goto <bb 11>; [11.00%]

  <bb 11> [local count: 118111600]:
  return;

}


