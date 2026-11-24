
;; Function run (run, funcdef_no=0, decl_uid=4477, cgraph_uid=1, symbol_order=0)

int run (int vc, int ac)
{
  int have_a;
  int have_v;
  int _1;
  int _30;

  <bb 2> [local count: 118111600]:
  if (vc_12(D) != 0)
    goto <bb 3>; [33.00%]
  else
    goto <bb 4>; [67.00%]

  <bb 3> [local count: 38976828]:
  add_v ();

  <bb 4> [local count: 118111600]:
  # have_v_2 = PHI <0(2), 1(3)>
  if (ac_15(D) != 0)
    goto <bb 5>; [33.00%]
  else
    goto <bb 6>; [67.00%]

  <bb 5> [local count: 38976828]:
  add_a ();

  <bb 6> [local count: 118111600]:
  # have_a_4 = PHI <0(4), 1(5)>
  if (have_v_2 != 0)
    goto <bb 7>; [33.00%]
  else
    goto <bb 8>; [67.00%]

  <bb 7> [local count: 38976828]:
  open_v ();

  <bb 8> [local count: 118111600]:
  if (have_a_4 != 0)
    goto <bb 9>; [33.00%]
  else
    goto <bb 10>; [67.00%]

  <bb 9> [local count: 38976828]:
  open_a ();

  <bb 10> [local count: 118111600]:
  # have_v_19 = PHI <have_v_2(8), have_v_2(9)>
  # have_a_25 = PHI <have_a_4(8), have_a_4(9)>
  _30 = have_v_19 | have_a_25;
  if (_30 != 0)
    goto <bb 11>; [89.00%]
  else
    goto <bb 15>; [11.00%]

  <bb 11> [local count: 955630224]:
  # have_v_31 = PHI <have_v_26(14), have_v_19(10)>
  # have_a_32 = PHI <have_a_11(14), have_a_25(10)>
  if (have_v_31 != 0)
    goto <bb 12>; [50.00%]
  else
    goto <bb 13>; [50.00%]

  <bb 12> [local count: 477815112]:
  have_v_23 = pick_v ();
  goto <bb 14>; [100.00%]

  <bb 13> [local count: 477815112]:
  have_a_21 = pick_a ();

  <bb 14> [local count: 955630224]:
  # have_v_26 = PHI <have_v_23(12), have_v_31(13)>
  # have_a_11 = PHI <have_a_32(12), have_a_21(13)>
  _1 = have_a_11 | have_v_26;
  if (_1 != 0)
    goto <bb 11>; [89.00%]
  else
    goto <bb 15>; [11.00%]

  <bb 15> [local count: 118111600]:
  return 0;

}


