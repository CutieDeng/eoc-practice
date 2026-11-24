
;; Function show (show, funcdef_no=2, decl_uid=4480, cgraph_uid=3, symbol_order=2)

void show (const struct cfg * c)
{
  int i;
  const int * _7;
  int _9;
  int verbose.0_10;
  int _11;
  int _12;
  int _13;
  int _21;
  int _23;

  <bb 2> [local count: 1073741824]:
  report (0);
  _21 = c_3(D)->n;
  if (_21 > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 6>; [11.00%]

  <bb 3> [local count: 8687547538]:
  # i_22 = PHI <i_8(5), 0(2)>
  _7 = &c_3(D)->vals[i_22];
  verbose.0_10 = verbose;
  if (verbose.0_10 != 0)
    goto <bb 4>; [33.00%]
  else
    goto <bb 5>; [67.00%]

  <bb 4> [local count: 2866890672]:
  report (i_22);

  <bb 5> [local count: 8687547538]:
  _11 = MEM <const struct cfg> [(const int *)c_3(D)].vals[i_22];
  report (_11);
  _12 = MEM[(const int *)_7 + 4B];
  _13 = i_22 + _12;
  report (_13);
  i_8 = i_22 + 1;
  _9 = c_3(D)->n;
  if (i_8 < _9)
    goto <bb 3>; [89.00%]
  else
    goto <bb 6>; [11.00%]

  <bb 6> [local count: 1073741824]:
  # _23 = PHI <_9(5), _21(2)>
  report (_23);
  report (-1);
  return;

}



;; Function touch (touch, funcdef_no=3, decl_uid=4486, cgraph_uid=5, symbol_order=4)

void touch (int r, int k, int * out)
{
  int * row;
  int _1;
  int _2;
  long unsigned int _3;
  long unsigned int _4;
  int * _5;
  int _6;

  <bb 2> [local count: 1073741824]:
  row_9 = &grid[r_7(D)][k_8(D)];
  _1 = MEM <int[4][6]> [(int *)&grid][r_7(D)][k_8(D)];
  *out_11(D) = _1;
  _2 = MEM[(int *)row_9 + 8B];
  MEM[(int *)out_11(D) + 4B] = _2;
  _3 = (long unsigned int) k_8(D);
  _4 = _3 * 4;
  _5 = &grid[1][2] + _4;
  _6 = *_5;
  MEM[(int *)out_11(D) + 8B] = _6;
  return;

}


