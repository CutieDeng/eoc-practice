
;; Function best (best, funcdef_no=3, decl_uid=5485, cgraph_uid=4, symbol_order=3)

int best (const int * p)
{
  int b;
  int _1;
  int _2;
  int _3;
  int _4;
  int _5;
  int _9;
  int _15;
  int _16;

  <bb 2> [local count: 132160232]:
  if (p_10(D) == 0B)
    goto <bb 8>; [10.63%]
  else
    goto <bb 3>; [89.37%]

  <bb 3> [local count: 118111600]:
  _15 = *p_10(D);
  if (_15 != 0)
    goto <bb 4>; [89.00%]
  else
    goto <bb 8>; [11.00%]

  <bb 4> [local count: 955630224]:
  # _16 = PHI <_5(7), _15(3)>
  # p_17 = PHI <p_12(7), p_10(D)(3)>
  # b_18 = PHI <b_7(7), 0(3)>
  if (b_18 == 0)
    goto <bb 6>; [50.00%]
  else
    goto <bb 5>; [50.00%]

  <bb 5> [local count: 477815112]:
  _1 = 44100 - _16;
  _2 = ABS_EXPR <_1>;
  _3 = 44100 - b_18;
  _4 = ABS_EXPR <_3>;
  if (_2 < _4)
    goto <bb 6>; [50.00%]
  else
    goto <bb 7>; [50.00%]

  <bb 6> [local count: 716722669]:

  <bb 7> [local count: 955630225]:
  # b_7 = PHI <b_18(5), _16(6)>
  p_12 = p_17 + 4;
  _5 = *p_12;
  if (_5 != 0)
    goto <bb 4>; [89.00%]
  else
    goto <bb 8>; [11.00%]

  <bb 8> [local count: 132160232]:
  # _9 = PHI <44100(2), b_7(7), 0(3)>
  return _9;

}



;; Function first_flag (first_flag, funcdef_no=4, decl_uid=5492, cgraph_uid=5, symbol_order=4)

void first_flag (int n)
{
  int i;
  int first;

  <bb 2> [local count: 118111600]:
  if (n_6(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 6>; [11.00%]

  <bb 3> [local count: 955630224]:
  # first_13 = PHI <0(5), 1(2)>
  # i_14 = PHI <i_9(5), 0(2)>
  if (first_13 != 0)
    goto <bb 4>; [33.00%]
  else
    goto <bb 5>; [67.00%]

  <bb 4> [local count: 315357972]:
  init ();

  <bb 5> [local count: 955630224]:
  body (i_14);
  i_9 = i_14 + 1;
  if (n_6(D) > i_9)
    goto <bb 3>; [89.00%]
  else
    goto <bb 6>; [11.00%]

  <bb 6> [local count: 118111600]:
  return;

}



;; Function drain (drain, funcdef_no=5, decl_uid=5501, cgraph_uid=6, symbol_order=5)

int drain (int * s)
{
  int ret;
  _Bool _1;
  _Bool _2;
  _Bool _3;
  _Bool _4;
  int _7;
  int _16;

  <bb 2> [local count: 113634474]:

  <bb 3> [local count: 1034442871]:
  ret_14 = recv (s_12(D));
  _1 = ret_14 == -35;
  _2 = ret_14 == -541478725;
  _3 = _1 | _2;
  if (_3 != 0)
    goto <bb 6>; [3.66%]
  else
    goto <bb 4>; [96.34%]

  <bb 4> [local count: 996582261]:
  if (ret_14 < 0)
    goto <bb 7>; [3.66%]
  else
    goto <bb 5>; [96.34%]

  <bb 5> [local count: 960107350]:
  emit (ret_14);
  if (ret_14 >= 0)
    goto <bb 3>; [95.91%]
  else
    goto <bb 6>; [4.09%]

  <bb 6> [local count: 77159562]:
  # ret_6 = PHI <ret_14(3), ret_14(5)>
  _4 = ret_6 == -541478725;
  _16 = (int) _4;

  <bb 7> [local count: 113634474]:
  # _7 = PHI <ret_14(4), _16(6)>
  return _7;

}



;; Function nested (nested, funcdef_no=6, decl_uid=5509, cgraph_uid=7, symbol_order=6)

int nested (const int * * rows, int n)
{
  int b;
  const int * p;
  int i;
  int t;
  long unsigned int _1;
  long unsigned int _2;
  const int * * _3;
  int _4;
  int _5;
  int _22;
  int _23;

  <bb 2> [local count: 14598063]:
  if (n_11(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 8>; [11.00%]

  <bb 3> [local count: 118111600]:
  # t_24 = PHI <t_15(7), 0(2)>
  # i_26 = PHI <i_16(7), 0(2)>
  _1 = (long unsigned int) i_26;
  _2 = _1 * 8;
  _3 = rows_13(D) + _2;
  p_14 = *_3;
  _22 = *p_14;
  if (_22 != 0)
    goto <bb 4>; [89.00%]
  else
    goto <bb 7>; [11.00%]

  <bb 4> [local count: 955630224]:
  # _23 = PHI <_5(6), _22(3)>
  # p_27 = PHI <p_17(6), p_14(3)>
  # b_28 = PHI <b_9(6), 0(3)>
  if (b_28 == 0)
    goto <bb 6>; [50.00%]
  else
    goto <bb 5>; [50.00%]

  <bb 5> [local count: 477815112]:
  _4 = MIN_EXPR <_23, b_28>;

  <bb 6> [local count: 955630224]:
  # b_9 = PHI <_4(5), _23(4)>
  p_17 = p_27 + 4;
  _5 = *p_17;
  if (_5 != 0)
    goto <bb 4>; [89.00%]
  else
    goto <bb 7>; [11.00%]

  <bb 7> [local count: 118111600]:
  # b_29 = PHI <b_9(6), 0(3)>
  t_15 = t_24 + b_29;
  i_16 = i_26 + 1;
  if (n_11(D) > i_16)
    goto <bb 3>; [89.00%]
  else
    goto <bb 8>; [11.00%]

  <bb 8> [local count: 14598063]:
  # t_25 = PHI <t_15(7), 0(2)>
  return t_25;

}


