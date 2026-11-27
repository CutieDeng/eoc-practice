
;; Function flip (flip, funcdef_no=0, decl_uid=4469, cgraph_uid=1, symbol_order=0)

int flip (int start, int end)
{
  char _1;
  int _2;
  int _3;
  char _4;
  unsigned char _5;
  unsigned char _6;
  char _7;

  <bb 2> [local count: 149451601]:
  if (start_14(D) == end_15(D))
    goto <bb 9>; [20.97%]
  else
    goto <bb 3>; [79.03%]

  <bb 3> [local count: 118111600]:
  if (start_14(D) > end_15(D))
    goto <bb 4>; [50.00%]
  else
    goto <bb 5>; [50.00%]

  <bb 4> [local count: 59055800]:

  <bb 5> [local count: 118111600]:
  # start_8 = PHI <start_14(D)(3), end_15(D)(4)>
  # end_10 = PHI <end_15(D)(3), start_14(D)(4)>
  mark (start_8, end_10);
  if (start_8 != end_10)
    goto <bb 6>; [89.00%]
  else
    goto <bb 9>; [11.00%]

  <bb 6> [local count: 955630224]:
  # start_23 = PHI <start_20(8), start_8(5)>
  _1 = buf[start_23];
  _2 = (int) _1;
  _3 = upper (_2);
  if (_3 != 0)
    goto <bb 7>; [50.00%]
  else
    goto <bb 8>; [50.00%]

  <bb 7> [local count: 477815112]:
  _4 = buf[start_23];
  _5 = (unsigned char) _4;
  _6 = _5 + 32;
  _7 = (char) _6;
  buf[start_23] = _7;

  <bb 8> [local count: 955630224]:
  start_20 = start_23 + 1;
  if (end_10 != start_20)
    goto <bb 6>; [89.00%]
  else
    goto <bb 9>; [11.00%]

  <bb 9> [local count: 149451601]:
  return 0;

}


