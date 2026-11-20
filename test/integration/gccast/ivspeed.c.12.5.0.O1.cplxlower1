
;; Function hot_loop (hot_loop, funcdef_no=3, decl_uid=4624, cgraph_uid=4, symbol_order=3)

int hot_loop (int n)
{
  int i;
  int s;
  int _7;

  <bb 2> [local count: 118111600]:
  if (n_5(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 3> [local count: 955630225]:
  # s_13 = PHI <s_8(3), 0(2)>
  # i_15 = PHI <i_9(3), 0(2)>
  _7 = get (i_15);
  s_8 = s_13 + _7;
  i_9 = i_15 + 1;
  if (n_5(D) > i_9)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 4> [local count: 118111600]:
  # s_14 = PHI <s_8(3), 0(2)>
  return s_14;

}



;; Function main (main, funcdef_no=4, decl_uid=4634, cgraph_uid=5, symbol_order=4) (executed once)

int main (int argc, char * * argv)
{
  int i;
  int err;
  int n;
  char * _1;
  int _2;
  int _3;
  int _4;
  int _5;
  int _6;
  int _9;

  <bb 2> [local count: 416739098]:
  _1 = MEM[(char * *)argv_14(D) + 8B];
  n_17 = atoi (_1);
  if (argc_18(D) <= 1)
    goto <bb 14>; [42.09%]
  else
    goto <bb 3>; [57.91%]

  <bb 3> [local count: 241333611]:
  _2 = get (-1);
  if (_2 < 0)
    goto <bb 14>; [28.13%]
  else
    goto <bb 4>; [71.87%]

  <bb 4> [local count: 173446466]:
  _3 = get (-2);
  if (_3 < 0)
    goto <bb 14>; [28.13%]
  else
    goto <bb 5>; [71.87%]

  <bb 5> [local count: 124655975]:
  _4 = get (-3);
  if (_4 < 0)
    goto <bb 14>; [16.16%]
  else
    goto <bb 15>; [83.84%]

  <bb 6> [local count: 124885879]:
  err_23 = get (i_8);
  if (err_23 < 0)
    goto <bb 13>; [2.75%]
  else
    goto <bb 7>; [97.25%]

  <bb 7> [local count: 121451517]:
  _5 = i_8 + 1;
  err_25 = get (_5);
  if (err_25 < 0)
    goto <bb 13>; [2.75%]
  else
    goto <bb 16>; [97.25%]

  <bb 16> [local count: 118111600]:
  goto <bb 9>; [100.00%]

  <bb 8> [local count: 955630225]:
  put (err_27);

  <bb 9> [local count: 1073741824]:
  _6 = i_8 + 2;
  err_27 = get (_6);
  if (err_27 >= 0)
    goto <bb 8>; [89.00%]
  else
    goto <bb 10>; [11.00%]

  <bb 10> [local count: 118111600]:
  if (err_27 == -35)
    goto <bb 17>; [20.24%]
  else
    goto <bb 11>; [79.76%]

  <bb 17> [local count: 23905788]:
  goto <bb 12>; [100.00%]

  <bb 11> [local count: 94205812]:
  if (err_27 == -541478725)
    goto <bb 14>; [50.00%]
  else
    goto <bb 13>; [50.00%]

  <bb 15> [local count: 104511569]:

  <bb 12> [local count: 128417357]:
  # i_8 = PHI <0(15), _5(17)>
  if (i_8 < n_17)
    goto <bb 6>; [97.25%]
  else
    goto <bb 14>; [2.75%]

  <bb 13> [local count: 53877185]:
  # err_7 = PHI <err_23(6), err_25(7), err_27(11)>
fail:
  put (err_7);

  <bb 14> [local count: 416739099]:
  # _9 = PHI <1(2), 2(3), 3(4), 4(5), 0(12), 1(13), 0(11)>
  return _9;

}


