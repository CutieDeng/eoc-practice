
;; Function use (use, funcdef_no=0, decl_uid=3610, cgraph_uid=1, symbol_order=1)

void use ()
{
  int i;

  <bb 2> [local count: 1073741824]:

  <bb 3> [local count: 4294967221]:
  # i_8 = PHI <i_4(3), 0(2)>
  g[i_8] = 0;
  i_4 = i_8 + 1;
  if (i_4 <= 3)
    goto <bb 3>; [80.00%]
  else
    goto <bb 4>; [20.00%]

  <bb 4> [local count: 1073741824]:
  return;

}



;; Function use2 (use2, funcdef_no=1, decl_uid=3613, cgraph_uid=2, symbol_order=2)

int use2 ()
{
  int s;
  int i;
  int _4;

  <bb 2> [local count: 1073741824]:

  <bb 3> [local count: 4294967221]:
  # i_9 = PHI <i_7(3), 0(2)>
  # s_10 = PHI <s_6(3), 0(2)>
  _4 = g[i_9];
  s_6 = _4 + s_10;
  i_7 = i_9 + 1;
  if (i_7 <= 3)
    goto <bb 3>; [80.00%]
  else
    goto <bb 4>; [20.00%]

  <bb 4> [local count: 1073741824]:
  # s_11 = PHI <s_6(3)>
  return s_11;

}


