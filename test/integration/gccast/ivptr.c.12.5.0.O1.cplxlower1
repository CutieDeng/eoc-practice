
;; Function scan (scan, funcdef_no=0, decl_uid=3610, cgraph_uid=1, symbol_order=0)

int scan (int argc, char * * argv)
{
  int v;
  char * _1;
  int _2;
  int _6;

  <bb 2> [local count: 114863530]:
  argc_10 = argc_9(D) + -1;
  argv_12 = argv_11(D) + 8;
  if (argc_10 != 0)
    goto <bb 3>; [94.50%]
  else
    goto <bb 5>; [5.50%]

  <bb 3> [local count: 1014686026]:
  # argc_23 = PHI <argc_17(4), argc_10(2)>
  # argv_24 = PHI <argv_18(4), argv_12(2)>
  # v_25 = PHI <v_16(4), 0(2)>
  _1 = *argv_24;
  _2 = match (_1);
  if (_2 != 0)
    goto <bb 4>; [94.50%]
  else
    goto <bb 6>; [5.50%]

  <bb 4> [local count: 958878296]:
  v_16 = v_25 + 1;
  argc_17 = argc_23 + -1;
  argv_18 = argv_24 + 8;
  if (argc_17 != 0)
    goto <bb 3>; [94.50%]
  else
    goto <bb 5>; [5.50%]

  <bb 5> [local count: 59055800]:
  # v_26 = PHI <v_16(4), 0(2)>
  use (v_26);

  <bb 6> [local count: 114863531]:
  # _6 = PHI <1(3), 0(5)>
  return _6;

}


