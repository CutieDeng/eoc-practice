
;; Function f (f, funcdef_no=0, decl_uid=4466, cgraph_uid=1, symbol_order=0)

int f (int n)
{
  int j;
  int i;
  int s;
  int _1;

  <bb 2> [local count: 58392251]:
  if (n_10(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 9>; [11.00%]

  <bb 3> [local count: 472446400]:
  # s_22 = PHI <s_2(8), 0(2)>
  # i_24 = PHI <i_16(8), 0(2)>
  _1 = get ();
  switch (_1) <default: <L15> [25.00%], case 1: <L1> [25.00%], case 2: <L17> [25.00%], case 3: <L6> [25.00%]>

  <bb 4> [local count: 118111600]:
<L17>:
  if (i_24 > 0)
    goto <bb 6>; [89.00%]
  else
    goto <bb 8>; [11.00%]

  <bb 5> [local count: 118111600]:
<L1>:
  s_15 = s_22 + 1;
  goto <bb 8>; [100.00%]

  <bb 6> [local count: 955630224]:
  # j_25 = PHI <j_14(6), 0(4)>
  use (j_25);
  j_14 = j_25 + 1;
  if (j_14 < i_24)
    goto <bb 6>; [89.00%]
  else
    goto <bb 8>; [11.00%]

  <bb 7> [local count: 118111600]:
<L6>:
  s_12 = s_22 + -2;

  <bb 8> [local count: 472446401]:
  # s_2 = PHI <s_15(5), s_22(6), s_12(7), s_22(3), s_22(4)>
<L15>:
  i_16 = i_24 + 1;
  if (n_10(D) > i_16)
    goto <bb 3>; [89.00%]
  else
    goto <bb 9>; [11.00%]

  <bb 9> [local count: 58392251]:
  # s_23 = PHI <s_2(8), 0(2)>
  return s_23;

}


