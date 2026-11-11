
;; Function s1 (s1, funcdef_no=0, decl_uid=3607, cgraph_uid=1, symbol_order=0)

unsigned int s1 (unsigned int x, unsigned int y, unsigned int z)
{
  unsigned int _1;
  unsigned int _5;

  <bb 2> [local count: 1073741824]:
  _1 = y_2(D) - z_3(D);
  _5 = _1 * x_4(D);
  return _5;

}



;; Function s2 (s2, funcdef_no=1, decl_uid=3612, cgraph_uid=2, symbol_order=1)

unsigned int s2 (unsigned int a, unsigned int b, unsigned int c)
{
  unsigned int _1;
  unsigned int _5;

  <bb 2> [local count: 1073741824]:
  _1 = a_2(D) - b_3(D);
  _5 = _1 + c_4(D);
  return _5;

}



;; Function s3 (s3, funcdef_no=2, decl_uid=3617, cgraph_uid=3, symbol_order=2)

unsigned int s3 (unsigned int a, unsigned int c, unsigned int d)
{
  unsigned int t;
  unsigned int _5;

  <bb 2> [local count: 1073741824]:
  t_3 = c_1(D) + d_2(D);
  _5 = a_4(D) - t_3;
  return _5;

}



;; Function s4 (s4, funcdef_no=3, decl_uid=3623, cgraph_uid=4, symbol_order=3)

unsigned int s4 (unsigned int a, unsigned int b, unsigned int c)
{
  unsigned int t;
  unsigned int _1;
  unsigned int _6;

  <bb 2> [local count: 1073741824]:
  t_3 = -a_2(D);
  _1 = t_3 - b_4(D);
  _6 = _1 + c_5(D);
  return _6;

}



;; Function s5 (s5, funcdef_no=4, decl_uid=3629, cgraph_uid=5, symbol_order=4)

unsigned int s5 (unsigned int * a, unsigned int k, int n)
{
  int i;
  unsigned int t;
  long unsigned int _1;
  long unsigned int _2;
  unsigned int * _3;
  unsigned int _4;
  unsigned int _5;

  <bb 2> [local count: 118111600]:
  if (n_8(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 3> [local count: 955630225]:
  # t_16 = PHI <t_12(3), 0(2)>
  # i_18 = PHI <i_13(3), 0(2)>
  _1 = (long unsigned int) i_18;
  _2 = _1 * 4;
  _3 = a_10(D) + _2;
  _4 = *_3;
  _5 = t_16 - _4;
  t_12 = _5 + k_11(D);
  i_13 = i_18 + 1;
  if (n_8(D) > i_13)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 4> [local count: 118111600]:
  # t_17 = PHI <t_12(3), 0(2)>
  return t_17;

}



;; Function s6 (s6, funcdef_no=5, decl_uid=3640, cgraph_uid=6, symbol_order=5)

unsigned int s6 (unsigned int a, unsigned int b, unsigned int c)
{
  unsigned int t;
  unsigned int _5;

  <bb 2> [local count: 1073741824]:
  t_3 = a_1(D) - b_2(D);
  _5 = t_3 - c_4(D);
  return _5;

}



;; Function s7 (s7, funcdef_no=6, decl_uid=3648, cgraph_uid=7, symbol_order=6)

unsigned int s7 (unsigned int a, unsigned int b, unsigned int c, unsigned int * p, int f)
{
  unsigned int r;
  unsigned int _1;
  unsigned int _2;
  unsigned int _15;

  <bb 2> [local count: 1073741824]:
  if (f_5(D) != 0)
    goto <bb 3>; [50.00%]
  else
    goto <bb 4>; [50.00%]

  <bb 3> [local count: 536870913]:
  _1 = a_8(D) - b_6(D);
  r_13 = _1 + c_7(D);
  *p_10(D) = r_13;
  goto <bb 5>; [100.00%]

  <bb 4> [local count: 536870913]:
  _2 = b_6(D) - c_7(D);
  r_9 = _2 + a_8(D);
  MEM[(unsigned int *)p_10(D) + 4B] = r_9;

  <bb 5> [local count: 1073741824]:
  # r_3 = PHI <r_13(3), r_9(4)>
  _15 = r_3 * 3;
  return _15;

}



;; Function s8 (s8, funcdef_no=7, decl_uid=3653, cgraph_uid=8, symbol_order=7)

unsigned int s8 (unsigned int a, unsigned int b)
{
  <bb 2> [local count: 1073741824]:
  return a_1(D);

}



;; Function s9 (s9, funcdef_no=8, decl_uid=3657, cgraph_uid=9, symbol_order=8)

unsigned int s9 (unsigned int a, unsigned int b)
{
  unsigned int t;
  unsigned int _4;

  <bb 2> [local count: 1073741824]:
  t_2 = -a_1(D);
  _4 = t_2 - b_3(D);
  return _4;

}



;; Function s10 (s10, funcdef_no=9, decl_uid=3662, cgraph_uid=10, symbol_order=9)

unsigned int s10 (unsigned int x, unsigned int y)
{
  unsigned int t;
  unsigned int _4;

  <bb 2> [local count: 1073741824]:
  t_2 = 5 - x_1(D);
  _4 = t_2 + y_3(D);
  return _4;

}


