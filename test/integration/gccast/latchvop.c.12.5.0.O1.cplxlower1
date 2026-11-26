
;; Function serve (serve, funcdef_no=0, decl_uid=3611, cgraph_uid=1, symbol_order=0)

void serve (int * s)
{
  int _1;
  int _2;
  int _4;
  int _5;
  int _6;

  <bb 2> [local count: 53020296]:
  goto <bb 9>; [100.00%]

  <bb 8> [local count: 1020721527]:

  <bb 9> [local count: 1073741824]:
  _1 = poll1 ();
  *s_10(D) = _1;
  _2 = check (s_10(D));
  if (_2 == 0)
    goto <bb 8>; [33.00%]
  else
    goto <bb 5>; [67.00%]

  <bb 5> [local count: 719407025]:
  _4 = MEM[(int *)s_10(D) + 4B];
  _5 = _4 & 4;
  if (_5 == 0)
    goto <bb 8>; [33.00%]
  else
    goto <bb 6>; [67.00%]

  <bb 6> [local count: 482002707]:
  _6 = act ();
  if (_6 != 0)
    goto <bb 7>; [11.00%]
  else
    goto <bb 8>; [89.00%]

  <bb 7> [local count: 53020298]:
  return;

}


