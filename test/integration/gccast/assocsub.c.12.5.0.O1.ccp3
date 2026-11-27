
;; Function flip (flip, funcdef_no=0, decl_uid=3612, cgraph_uid=1, symbol_order=0)

int flip (int start, int end)
{
  char * buf.0_1;
  sizetype _2;
  char * _3;
  char _4;
  int _5;
  int _6;
  char * buf.1_7;
  char * _8;
  char _9;
  unsigned char _10;
  unsigned char _11;
  char _12;

  <bb 2> [local count: 149451601]:
  if (start_19(D) == end_20(D))
    goto <bb 9>; [20.97%]
  else
    goto <bb 3>; [79.03%]

  <bb 3> [local count: 118111600]:
  if (start_19(D) > end_20(D))
    goto <bb 4>; [50.00%]
  else
    goto <bb 5>; [50.00%]

  <bb 4> [local count: 59055800]:

  <bb 5> [local count: 118111600]:
  # start_13 = PHI <start_19(D)(3), end_20(D)(4)>
  # end_15 = PHI <end_20(D)(3), start_19(D)(4)>
  mark (start_13, end_15);
  if (start_13 != end_15)
    goto <bb 6>; [89.00%]
  else
    goto <bb 9>; [11.00%]

  <bb 6> [local count: 955630225]:
  # start_28 = PHI <start_25(8), start_13(5)>
  buf.0_1 = buf;
  _2 = (sizetype) start_28;
  _3 = buf.0_1 + _2;
  _4 = *_3;
  _5 = (int) _4;
  _6 = upper (_5);
  if (_6 != 0)
    goto <bb 7>; [50.00%]
  else
    goto <bb 8>; [50.00%]

  <bb 7> [local count: 477815112]:
  buf.1_7 = buf;
  _8 = buf.1_7 + _2;
  _9 = *_8;
  _10 = (unsigned char) _9;
  _11 = _10 + 32;
  _12 = (char) _11;
  *_8 = _12;

  <bb 8> [local count: 955630225]:
  start_25 = start_28 + 1;
  if (end_15 != start_25)
    goto <bb 6>; [89.00%]
  else
    goto <bb 9>; [11.00%]

  <bb 9> [local count: 149451601]:
  return 0;

}


