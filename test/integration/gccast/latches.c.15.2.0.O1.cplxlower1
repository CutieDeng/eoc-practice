
;; Function two (two, funcdef_no=0, decl_uid=4469, cgraph_uid=1, symbol_order=0)

struct N * two (struct N * a, struct N * b)
{
  struct N * t;
  struct N head;
  int _1;
  _Bool _2;
  _Bool _3;
  _Bool _4;
  struct N * iftmp.0_8;
  struct N * _16;
  _Bool _29;
  _Bool _30;
  _Bool _31;

  <bb 2> [local count: 118111598]:
  _29 = a_10(D) != 0B;
  _30 = b_11(D) != 0B;
  _31 = _29 & _30;
  if (_31 != 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 7>; [11.00%]

  <bb 3> [local count: 955630224]:
  # a_32 = PHI <a_20(6), a_10(D)(2)>
  # b_34 = PHI <b_23(6), b_11(D)(2)>
  # t_36 = PHI <t_13(6), &head(2)>
  _1 = cmp (a_32, b_34);
  if (_1 <= 0)
    goto <bb 4>; [41.00%]
  else
    goto <bb 5>; [59.00%]

  <bb 4> [local count: 391808389]:
  t_36->next = a_32;
  a_24 = a_32->next;
  goto <bb 6>; [100.00%]

  <bb 5> [local count: 563821836]:
  t_36->next = b_34;
  b_21 = b_34->next;

  <bb 6> [local count: 955630226]:
  # a_20 = PHI <a_32(5), a_24(4)>
  # b_23 = PHI <b_21(5), b_34(4)>
  # t_13 = PHI <b_34(5), a_32(4)>
  _2 = a_20 != 0B;
  _3 = b_23 != 0B;
  _4 = _2 & _3;
  if (_4 != 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 7>; [11.00%]

  <bb 7> [local count: 118111600]:
  # a_33 = PHI <a_20(6), a_10(D)(2)>
  # b_35 = PHI <b_23(6), b_11(D)(2)>
  # t_37 = PHI <t_13(6), &head(2)>
  if (a_33 != 0B)
    goto <bb 9>; [70.00%]
  else
    goto <bb 8>; [30.00%]

  <bb 8> [local count: 35433480]:

  <bb 9> [local count: 118111600]:
  # iftmp.0_8 = PHI <a_33(7), b_35(8)>
  t_37->next = iftmp.0_8;
  _16 = head.next;
  head ={v} {CLOBBER(eos)};
  return _16;

}



;; Function three (three, funcdef_no=1, decl_uid=4478, cgraph_uid=2, symbol_order=1)

int three (int * p, int n)
{
  int s;
  int i;
  long unsigned int _1;
  long unsigned int _2;
  int * _3;
  int _4;

  <bb 2> [local count: 118111600]:
  if (n_9(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 9>; [11.00%]

  <bb 3> [local count: 955630224]:
  # i_20 = PHI <i_5(8), 0(2)>
  # s_21 = PHI <s_6(8), 0(2)>
  _1 = (long unsigned int) i_20;
  _2 = _1 * 4;
  _3 = p_11(D) + _2;
  _4 = *_3;
  if (_4 > 10)
    goto <bb 4>; [50.00%]
  else
    goto <bb 5>; [50.00%]

  <bb 4> [local count: 477815112]:
  s_16 = s_21 + 2;
  i_17 = i_20 + 2;
  goto <bb 8>; [100.00%]

  <bb 5> [local count: 477815112]:
  if (_4 < 0)
    goto <bb 6>; [41.00%]
  else
    goto <bb 7>; [59.00%]

  <bb 6> [local count: 195904194]:
  s_14 = s_21 + -1;
  i_15 = i_20 + 3;
  goto <bb 8>; [100.00%]

  <bb 7> [local count: 281910918]:
  s_12 = _4 + s_21;
  i_13 = i_20 + 1;

  <bb 8> [local count: 955630224]:
  # i_5 = PHI <i_15(6), i_13(7), i_17(4)>
  # s_6 = PHI <s_14(6), s_12(7), s_16(4)>
  if (i_5 < n_9(D))
    goto <bb 3>; [89.00%]
  else
    goto <bb 9>; [11.00%]

  <bb 9> [local count: 118111600]:
  # s_22 = PHI <s_6(8), 0(2)>
  return s_22;

}



;; Function entries (entries, funcdef_no=2, decl_uid=4490, cgraph_uid=3, symbol_order=2)

int entries (int * p, int n, int c, int a, int b)
{
  int s;
  int i;
  long unsigned int _1;
  long unsigned int _2;
  int * _3;
  int _4;

  <bb 2> [local count: 118111600]:
  if (c_8(D) != 0)
    goto <bb 3>; [50.00%]
  else
    goto <bb 4>; [50.00%]

  <bb 3> [local count: 59055800]:

  <bb 4> [local count: 118111600]:
  # i_15 = PHI <a_7(D)(2), b_9(D)(3)>
  # s_16 = PHI <0(2), 0(3)>
  if (n_10(D) > i_15)
    goto <bb 5>; [89.00%]
  else
    goto <bb 6>; [11.00%]

  <bb 5> [local count: 955630224]:
  # i_19 = PHI <i_14(5), i_15(4)>
  # s_20 = PHI <s_13(5), s_16(4)>
  _1 = (long unsigned int) i_19;
  _2 = _1 * 4;
  _3 = p_12(D) + _2;
  _4 = *_3;
  s_13 = _4 + s_20;
  i_14 = i_19 + 1;
  if (n_10(D) > i_14)
    goto <bb 5>; [89.00%]
  else
    goto <bb 6>; [11.00%]

  <bb 6> [local count: 118111600]:
  # s_21 = PHI <s_13(5), s_16(4)>
  return s_21;

}


