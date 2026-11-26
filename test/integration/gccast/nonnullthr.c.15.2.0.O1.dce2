
;; Function strl (strl, funcdef_no=0, decl_uid=4473, cgraph_uid=1, symbol_order=0)

int strl (char * t, int k)
{
  long unsigned int n;
  int _1;
  int _9;

  <bb 2> [local count: 1073741824]:
  if (k_4(D) != 0)
    goto <bb 3>; [50.00%]
  else
    goto <bb 4>; [50.00%]

  <bb 3> [local count: 536870912]:
  n_7 = strlen (t_6(D));
  goto <bb 5>; [100.00%]

  <bb 4> [local count: 536870912]:
  if (t_6(D) == 0B)
    goto <bb 6>; [0.45%]
  else
    goto <bb 5>; [99.55%]

  <bb 5> [local count: 1071325904]:
  # n_3 = PHI <0(4), n_7(3)>
  sink (t_6(D));
  _9 = (int) n_3;

  <bb 6> [local count: 1073741824]:
  # _1 = PHI <-1(4), _9(5)>
  return _1;

}



;; Function pos (pos, funcdef_no=1, decl_uid=4479, cgraph_uid=2, symbol_order=1)

int pos (char * a, char * b, int k)
{
  int _1;

  <bb 2> [local count: 1073741824]:
  if (k_4(D) != 0)
    goto <bb 3>; [33.00%]
  else
    goto <bb 4>; [67.00%]

  <bb 3> [local count: 354334800]:
  put2 (a_6(D), b_7(D));

  <bb 4> [local count: 1073741824]:
  if (a_6(D) == 0B)
    goto <bb 7>; [0.45%]
  else
    goto <bb 5>; [99.55%]

  <bb 5> [local count: 1068909984]:
  if (b_7(D) == 0B)
    goto <bb 7>; [0.91%]
  else
    goto <bb 6>; [99.09%]

  <bb 6> [local count: 1059182906]:
  sink (a_6(D));

  <bb 7> [local count: 1073741824]:
  # _1 = PHI <-2(4), -1(5), 0(6)>
  return _1;

}



;; Function all (all, funcdef_no=2, decl_uid=4484, cgraph_uid=3, symbol_order=2)

int all (char * a, char * b, int k)
{
  int _1;

  <bb 2> [local count: 1073741824]:
  if (k_3(D) != 0)
    goto <bb 3>; [33.00%]
  else
    goto <bb 4>; [67.00%]

  <bb 3> [local count: 354334800]:
  putall (a_5(D), b_6(D));
  goto <bb 5>; [100.00%]

  <bb 4> [local count: 719407024]:
  if (a_5(D) == 0B)
    goto <bb 7>; [0.45%]
  else
    goto <bb 5>; [99.55%]

  <bb 5> [local count: 1070504491]:
  if (b_6(D) == 0B)
    goto <bb 7>; [0.91%]
  else
    goto <bb 6>; [99.09%]

  <bb 6> [local count: 1060762903]:
  sink (b_6(D));

  <bb 7> [local count: 1073741824]:
  # _1 = PHI <-1(4), -2(5), 0(6)>
  return _1;

}


