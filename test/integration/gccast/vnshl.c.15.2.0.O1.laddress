
;; Function l1 (l1, funcdef_no=0, decl_uid=4463, cgraph_uid=1, symbol_order=0)

void l1 (unsigned int x, unsigned int * p)
{
  unsigned int a;

  <bb 2> [local count: 1073741824]:
  a_2 = x_1(D) * 4;
  *p_4(D) = a_2;
  MEM[(unsigned int *)p_4(D) + 4B] = a_2;
  return;

}



;; Function l2 (l2, funcdef_no=1, decl_uid=4469, cgraph_uid=2, symbol_order=1)

void l2 (unsigned int x, unsigned int * p)
{
  unsigned int b;

  <bb 2> [local count: 1073741824]:
  b_2 = x_1(D) << 2;
  *p_4(D) = b_2;
  MEM[(unsigned int *)p_4(D) + 4B] = b_2;
  return;

}



;; Function l3 (l3, funcdef_no=2, decl_uid=4475, cgraph_uid=3, symbol_order=2)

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



;; Function l4 (l4, funcdef_no=3, decl_uid=4481, cgraph_uid=4, symbol_order=3)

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



;; Function l5 (l5, funcdef_no=4, decl_uid=4489, cgraph_uid=5, symbol_order=4)

void l5 (long unsigned int x, long unsigned int * p, long unsigned int * q, int n)
{
  int i;
  long unsigned int _1;
  long unsigned int _2;
  long unsigned int * _3;
  long unsigned int _4;
  long unsigned int * _5;

  <bb 2> [local count: 118111600]:
  if (n_9(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 3> [local count: 955630224]:
  # i_18 = PHI <i_15(3), 0(2)>
  _1 = (long unsigned int) i_18;
  _2 = _1 * 8;
  _3 = p_10(D) + _2;
  _4 = x_11(D) << 5;
  *_3 = _4;
  _5 = q_13(D) + _2;
  *_5 = _4;
  i_15 = i_18 + 1;
  if (n_9(D) > i_15)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 4> [local count: 118111600]:
  return;

}


