
;; Function nn_pre (nn_pre, funcdef_no=0, decl_uid=3606, cgraph_uid=1, symbol_order=0)

int nn_pre (int * p, int n)
{
  int i;
  int s;

  <bb 2> [local count: 118111598]:
  s_6 = *p_5(D);
  if (n_7(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 6>; [11.00%]

  <bb 3> [local count: 955630225]:
  # s_12 = PHI <s_1(5), s_6(2)>
  # i_14 = PHI <i_9(5), 0(2)>
  if (p_5(D) != 0B)
    goto <bb 4>; [70.00%]
  else
    goto <bb 5>; [30.00%]

  <bb 4> [local count: 668941161]:
  s_8 = s_12 + i_14;

  <bb 5> [local count: 955630226]:
  # s_1 = PHI <s_12(3), s_8(4)>
  i_9 = i_14 + 1;
  if (n_7(D) > i_9)
    goto <bb 3>; [89.00%]
  else
    goto <bb 6>; [11.00%]

  <bb 6> [local count: 118111600]:
  # s_13 = PHI <s_1(5), s_6(2)>
  return s_13;

}



;; Function nn_cast (nn_cast, funcdef_no=1, decl_uid=3616, cgraph_uid=2, symbol_order=1)

long unsigned int nn_cast (int * p, int n)
{
  long unsigned int u;
  int x;
  long unsigned int _1;
  long unsigned int _2;
  long unsigned int _3;
  long unsigned int _9;

  <bb 2> [local count: 1073741824]:
  x_6 = *p_5(D);
  u_7 = (long unsigned int) p_5(D);
  _1 = (long unsigned int) x_6;
  _2 = _1 + u_7;
  _3 = (long unsigned int) n_8(D);
  _9 = _2 + _3;
  return _9;

}



;; Function nn_store (nn_store, funcdef_no=2, decl_uid=3622, cgraph_uid=3, symbol_order=2)

int nn_store (int * p, int v)
{
  _Bool _1;
  int _6;

  <bb 2> [local count: 1073741824]:
  *p_3(D) = v_4(D);
  _1 = p_3(D) == 0B;
  _6 = (int) _1;
  return _6;

}



;; Function nn_loop (nn_loop, funcdef_no=3, decl_uid=3626, cgraph_uid=4, symbol_order=3)

int nn_loop (int * * pp, int n)
{
  int * p;
  int i;
  int s;
  long unsigned int _1;
  long unsigned int _2;
  int * * _3;
  int _4;

  <bb 2> [local count: 118111598]:
  if (n_8(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 6>; [11.00%]

  <bb 3> [local count: 955630225]:
  # s_17 = PHI <s_5(5), 0(2)>
  # i_19 = PHI <i_14(5), 0(2)>
  _1 = (long unsigned int) i_19;
  _2 = _1 * 8;
  _3 = pp_10(D) + _2;
  p_11 = *_3;
  _4 = *p_11;
  s_12 = _4 + s_17;
  if (p_11 != 0B)
    goto <bb 4>; [70.00%]
  else
    goto <bb 5>; [30.00%]

  <bb 4> [local count: 668941161]:
  s_13 = s_12 + 1;

  <bb 5> [local count: 955630226]:
  # s_5 = PHI <s_12(3), s_13(4)>
  i_14 = i_19 + 1;
  if (n_8(D) > i_14)
    goto <bb 3>; [89.00%]
  else
    goto <bb 6>; [11.00%]

  <bb 6> [local count: 118111600]:
  # s_18 = PHI <s_5(5), 0(2)>
  return s_18;

}


