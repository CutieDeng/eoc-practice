
;; Function m1 (m1, funcdef_no=0, decl_uid=4463, cgraph_uid=1, symbol_order=0)

unsigned int m1 (unsigned int a, unsigned int b)
{
  unsigned int t;
  unsigned int _4;

  <bb 2> [local count: 1073741824]:
  t_2 = -a_1(D);
  _4 = t_2 * b_3(D);
  return _4;

}



;; Function m2 (m2, funcdef_no=1, decl_uid=4469, cgraph_uid=2, symbol_order=1)

unsigned int m2 (unsigned int a, unsigned int b, unsigned int c)
{
  unsigned int u;
  unsigned int t;
  unsigned int _6;

  <bb 2> [local count: 1073741824]:
  t_2 = -a_1(D);
  u_4 = t_2 * b_3(D);
  _6 = u_4 * c_5(D);
  return _6;

}



;; Function m3 (m3, funcdef_no=2, decl_uid=4476, cgraph_uid=3, symbol_order=2)

unsigned int m3 (unsigned int a, unsigned int b, unsigned int c)
{
  unsigned int v;
  unsigned int u;
  unsigned int t;
  unsigned int _7;

  <bb 2> [local count: 1073741824]:
  t_2 = -a_1(D);
  u_4 = t_2 * c_3(D);
  v_6 = -b_5(D);
  _7 = u_4 * v_6;
  return _7;

}



;; Function m5 (m5, funcdef_no=3, decl_uid=4485, cgraph_uid=4, symbol_order=3)

unsigned int m5 (unsigned int a, unsigned int b, unsigned int c, unsigned int d)
{
  unsigned int u;
  unsigned int t;
  unsigned int _8;

  <bb 2> [local count: 1073741824]:
  t_2 = -c_1(D);
  u_5 = a_3(D) * b_4(D);
  u_6 = t_2 * u_5;
  _8 = u_6 * d_7(D);
  return _8;

}



;; Function m6 (m6, funcdef_no=4, decl_uid=4492, cgraph_uid=5, symbol_order=4)

unsigned int m6 (unsigned int * p, unsigned int b, int n)
{
  unsigned int t;
  int i;
  unsigned int s;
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

  <bb 3> [local count: 955630224]:
  # s_17 = PHI <s_13(3), 1(2)>
  # i_19 = PHI <i_14(3), 0(2)>
  _1 = (long unsigned int) i_19;
  _2 = _1 * 4;
  _3 = p_10(D) + _2;
  _4 = *_3;
  t_11 = -_4;
  _5 = s_17 * t_11;
  s_13 = _5 * b_12(D);
  i_14 = i_19 + 1;
  if (n_8(D) > i_14)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 4> [local count: 118111600]:
  # s_18 = PHI <s_13(3), 1(2)>
  return s_18;

}


