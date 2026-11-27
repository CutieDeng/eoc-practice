
;; Function serve (serve, funcdef_no=0, decl_uid=3611, cgraph_uid=1, symbol_order=0) (executed once)

void serve ()
{
  int c;
  int _1;

  <bb 5> [local count: 10631108]:
  goto <bb 8>; [100.00%]

  <bb 7> [local count: 1073741825]:

  <bb 8> [local count: 1073741824]:
  c_5 = get ();
  if (c_5 > 10)
    goto <bb 3>; [67.00%]
  else
    goto <bb 4>; [33.00%]

  <bb 3> [local count: 719407025]:
  put (c_5);
  goto <bb 7>; [100.00%]

  <bb 4> [local count: 354334800]:
  _1 = -c_5;
  put (_1);
  goto <bb 7>; [100.00%]

}



;; Function either (either, funcdef_no=1, decl_uid=3618, cgraph_uid=2, symbol_order=1)

int either (int n)
{
  int _1;
  int _11;

  <bb 2> [local count: 12505715]:
  if (n_5(D) < 0)
    goto <bb 3>; [14.99%]
  else
    goto <bb 7>; [85.01%]

  <bb 7> [local count: 10631108]:
  goto <bb 4>; [100.00%]

  <bb 3> [local count: 1874607]:
  _11 = get ();
  return _11;

  <bb 4> [local count: 1073741824]:
  # n_2 = PHI <n_5(D)(7), n_9(6)>
  _1 = ready (n_2);
  if (_1 != 0)
    goto <bb 5>; [50.00%]
  else
    goto <bb 6>; [50.00%]

  <bb 5> [local count: 536870913]:
  put (n_2);

  <bb 6> [local count: 1073741824]:
  n_9 = n_2 + 1;
  goto <bb 4>; [100.00%]

}



;; Function nested (nested, funcdef_no=2, decl_uid=3624, cgraph_uid=3, symbol_order=2) (executed once)

void nested (int n)
{
  int i;
  int _1;

  <bb 2> [local count: 1137263]:
  goto <bb 4>; [100.00%]

  <bb 3> [local count: 114863531]:

  <bb 4> [local count: 114863530]:
  if (n_8(D) > 0)
    goto <bb 6>; [94.50%]
  else
    goto <bb 7>; [5.50%]

  <bb 5> [local count: 958878295]:
  i_10 = i_15 + 1;
  if (n_8(D) > i_10)
    goto <bb 6>; [94.50%]
  else
    goto <bb 7>; [5.50%]

  <bb 6> [local count: 1014686025]:
  # i_15 = PHI <i_10(5), 0(4)>
  _1 = ready (i_15);
  if (_1 != 0)
    goto <bb 5>; [94.50%]
  else
    goto <bb 7>; [5.50%]

  <bb 7> [local count: 114863531]:
  # i_16 = PHI <i_10(5), i_15(6), 0(4)>
  if (i_16 > 3)
    goto <bb 8>; [67.00%]
  else
    goto <bb 9>; [33.00%]

  <bb 8> [local count: 76958566]:
  put (i_16);
  goto <bb 3>; [100.00%]

  <bb 9> [local count: 37904965]:
  put (n_8(D));
  goto <bb 3>; [100.00%]

}


