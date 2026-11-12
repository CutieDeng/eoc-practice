
;; Function l1 (l1, funcdef_no=0, decl_uid=3606, cgraph_uid=1, symbol_order=0)

void l1 (unsigned int x, unsigned int * p)
{
  unsigned int b;
  unsigned int a;

  <bb 2> [local count: 1073741824]:
  a_2 = x_1(D) * 4;
  b_3 = x_1(D) << 2;
  *p_5(D) = a_2;
  MEM[(unsigned int *)p_5(D) + 4B] = b_3;
  return;

}



;; Function l2 (l2, funcdef_no=1, decl_uid=3612, cgraph_uid=2, symbol_order=1)

void l2 (unsigned int x, unsigned int * p)
{
  unsigned int a;
  unsigned int b;

  <bb 2> [local count: 1073741824]:
  b_2 = x_1(D) << 2;
  a_3 = x_1(D) * 4;
  *p_5(D) = b_2;
  MEM[(unsigned int *)p_5(D) + 4B] = a_3;
  return;

}



;; Function l3 (l3, funcdef_no=2, decl_uid=3618, cgraph_uid=3, symbol_order=2)

unsigned int l3 (unsigned int x, unsigned int y)
{
  unsigned int u;
  unsigned int t;
  unsigned int _5;

  <bb 2> [local count: 1073741824]:
  t_2 = x_1(D) << 3;
  u_4 = t_2 + y_3(D);
  _5 = y_3(D) * u_4;
  return _5;

}



;; Function l4 (l4, funcdef_no=3, decl_uid=3624, cgraph_uid=4, symbol_order=3)

void l4 (int x, int * p)
{
  int b;
  int a;

  <bb 2> [local count: 1073741824]:
  a_2 = x_1(D) * 4;
  b_3 = x_1(D) << 2;
  *p_5(D) = a_2;
  MEM[(int *)p_5(D) + 4B] = b_3;
  return;

}



;; Function l5 (l5, funcdef_no=4, decl_uid=3632, cgraph_uid=5, symbol_order=4)

void l5 (long unsigned int x, long unsigned int * p, long unsigned int * q, int n)
{
  int i;
  long unsigned int _1;
  long unsigned int _2;
  long unsigned int * _3;
  long unsigned int _4;
  long unsigned int * _5;
  long unsigned int _6;

  <bb 2> [local count: 118111600]:
  if (n_10(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 3> [local count: 955630225]:
  # i_19 = PHI <i_16(3), 0(2)>
  _1 = (long unsigned int) i_19;
  _2 = _1 * 8;
  _3 = p_11(D) + _2;
  _4 = x_12(D) << 5;
  *_3 = _4;
  _5 = q_14(D) + _2;
  _6 = x_12(D) * 32;
  *_5 = _6;
  i_16 = i_19 + 1;
  if (n_10(D) > i_16)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 4> [local count: 118111600]:
  return;

}


