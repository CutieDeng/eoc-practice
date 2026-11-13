
;; Function r1 (r1, funcdef_no=0, decl_uid=3607, cgraph_uid=1, symbol_order=0)

int r1 (int a)
{
  int t;

  <bb 2> [local count: 1073741824]:
  t_2 = a_1(D) / 16;
  g (t_2);
  return 0;

}



;; Function r2 (r2, funcdef_no=1, decl_uid=3612, cgraph_uid=2, symbol_order=1)

unsigned int r2 (unsigned int u, unsigned int * p)
{
  unsigned int t;

  <bb 2> [local count: 1073741824]:
  t_2 = u_1(D) / 3;
  *p_4(D) = t_2;
  return 0;

}



;; Function r3 (r3, funcdef_no=2, decl_uid=3618, cgraph_uid=3, symbol_order=2)

int r3 (int n, int a, int * q)
{
  int d;
  int i;
  long unsigned int _1;
  long unsigned int _2;
  int * _3;

  <bb 2> [local count: 118111600]:
  if (n_7(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 3> [local count: 955630225]:
  # i_15 = PHI <i_12(3), 0(2)>
  d_9 = a_8(D) / 8;
  _1 = (long unsigned int) i_15;
  _2 = _1 * 4;
  _3 = q_10(D) + _2;
  *_3 = d_9;
  i_12 = i_15 + 1;
  if (n_7(D) > i_12)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 4> [local count: 118111600]:
  return 0;

}



;; Function r4 (r4, funcdef_no=3, decl_uid=3629, cgraph_uid=4, symbol_order=3)

int r4 (unsigned char c, int * p)
{
  int t;
  unsigned char _1;
  _Bool _2;
  int _8;

  <bb 2> [local count: 1073741824]:
  _1 = c_3(D) / 5;
  t_4 = (int) _1;
  *p_6(D) = t_4;
  _2 = t_4 <= 59;
  _8 = (int) _2;
  return _8;

}



;; Function r5 (r5, funcdef_no=4, decl_uid=3633, cgraph_uid=5, symbol_order=4)

int r5 (int a)
{
  _Bool _1;
  int _3;
  unsigned int _5;
  unsigned int _6;

  <bb 2> [local count: 1073741824]:
  _5 = (unsigned int) a_2(D);
  _6 = _5 + 4294967266;
  _1 = _6 <= 9;
  _3 = (int) _1;
  return _3;

}



;; Function r6 (r6, funcdef_no=5, decl_uid=3637, cgraph_uid=6, symbol_order=5)

int r6 (int a)
{
  _Bool _1;
  int _3;

  <bb 2> [local count: 1073741824]:
  _1 = a_2(D) < -23;
  _3 = (int) _1;
  return _3;

}



;; Function r7 (r7, funcdef_no=6, decl_uid=3641, cgraph_uid=7, symbol_order=6)

int r7 (int a)
{
  _Bool _1;
  int _3;
  unsigned int _5;
  unsigned int _6;

  <bb 2> [local count: 1073741824]:
  _5 = (unsigned int) a_2(D);
  _6 = _5 + 3;
  _1 = _6 > 6;
  _3 = (int) _1;
  return _3;

}



;; Function r8 (r8, funcdef_no=7, decl_uid=3647, cgraph_uid=8, symbol_order=7)

int r8 (int a, int b, int * p)
{
  int u;
  int t;
  int _8;

  <bb 2> [local count: 1073741824]:
  t_2 = a_1(D) / 8;
  u_4 = t_2 + b_3(D);
  *p_6(D) = u_4;
  _8 = t_2 + 1;
  return _8;

}


