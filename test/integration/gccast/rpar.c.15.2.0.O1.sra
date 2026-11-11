
;; Function p1 (p1, funcdef_no=0, decl_uid=4465, cgraph_uid=1, symbol_order=0)

unsigned int p1 (unsigned int a, unsigned int b, unsigned int c, unsigned int d)
{
  unsigned int _1;
  unsigned int _2;
  unsigned int _7;

  <bb 2> [local count: 1073741824]:
  _1 = a_3(D) + b_4(D);
  _2 = _1 + c_5(D);
  _7 = _2 + d_6(D);
  return _7;

}



;; Function p2 (p2, funcdef_no=1, decl_uid=4468, cgraph_uid=2, symbol_order=1)

unsigned int p2 (unsigned int * a)
{
  unsigned int _1;
  unsigned int _2;
  unsigned int _3;
  unsigned int _4;
  unsigned int _5;
  unsigned int _6;
  unsigned int _7;
  unsigned int _8;
  unsigned int _11;

  <bb 2> [local count: 1073741824]:
  _1 = *a_10(D);
  _2 = MEM[(unsigned int *)a_10(D) + 4B];
  _3 = _1 + _2;
  _4 = MEM[(unsigned int *)a_10(D) + 8B];
  _5 = _3 + _4;
  _6 = MEM[(unsigned int *)a_10(D) + 12B];
  _7 = _5 + _6;
  _8 = MEM[(unsigned int *)a_10(D) + 16B];
  _11 = _7 + _8;
  return _11;

}



;; Function p3 (p3, funcdef_no=2, decl_uid=4472, cgraph_uid=3, symbol_order=2)

unsigned int p3 (unsigned int * a, unsigned int x)
{
  unsigned int _1;
  unsigned int _2;
  unsigned int _3;
  unsigned int _4;
  unsigned int _5;
  unsigned int _6;
  unsigned int _7;
  unsigned int _8;
  unsigned int _9;
  unsigned int _13;

  <bb 2> [local count: 1073741824]:
  _1 = *a_11(D);
  _2 = MEM[(unsigned int *)a_11(D) + 4B];
  _3 = _1 * _2;
  _4 = _3 * x_12(D);
  _5 = MEM[(unsigned int *)a_11(D) + 8B];
  _6 = _4 * _5;
  _7 = MEM[(unsigned int *)a_11(D) + 12B];
  _8 = _6 * _7;
  _9 = MEM[(unsigned int *)a_11(D) + 16B];
  _13 = _8 * _9;
  return _13;

}



;; Function p4 (p4, funcdef_no=3, decl_uid=4475, cgraph_uid=4, symbol_order=3)

int p4 (int * a)
{
  int _1;
  int _2;
  int _3;
  int _4;
  int _5;
  int _6;
  int _7;
  int _8;
  int _9;
  int _10;
  int _13;

  <bb 2> [local count: 1073741824]:
  _1 = *a_12(D);
  _2 = MEM[(int *)a_12(D) + 4B];
  _3 = _1 & _2;
  _4 = MEM[(int *)a_12(D) + 8B];
  _5 = _3 & _4;
  _6 = MEM[(int *)a_12(D) + 12B];
  _7 = _5 & _6;
  _8 = MEM[(int *)a_12(D) + 16B];
  _9 = _7 & _8;
  _10 = MEM[(int *)a_12(D) + 20B];
  _13 = _9 & _10;
  return _13;

}



;; Function p5 (p5, funcdef_no=4, decl_uid=4483, cgraph_uid=5, symbol_order=4)

unsigned int p5 (unsigned int * a, unsigned int * b, unsigned int * c, unsigned int * d, unsigned int * e, int n)
{
  int i;
  unsigned int t;
  long unsigned int _1;
  long unsigned int _2;
  unsigned int * _3;
  unsigned int _4;
  unsigned int _5;
  unsigned int * _6;
  unsigned int _7;
  unsigned int _8;
  unsigned int * _9;
  unsigned int _10;
  unsigned int _11;
  unsigned int * _12;
  unsigned int _13;
  unsigned int _14;
  unsigned int * _15;
  unsigned int _16;

  <bb 2> [local count: 118111600]:
  if (n_19(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 3> [local count: 955630224]:
  # t_30 = PHI <t_26(3), 0(2)>
  # i_32 = PHI <i_27(3), 0(2)>
  _1 = (long unsigned int) i_32;
  _2 = _1 * 4;
  _3 = a_21(D) + _2;
  _4 = *_3;
  _5 = _4 + t_30;
  _6 = b_22(D) + _2;
  _7 = *_6;
  _8 = _5 + _7;
  _9 = c_23(D) + _2;
  _10 = *_9;
  _11 = _8 + _10;
  _12 = d_24(D) + _2;
  _13 = *_12;
  _14 = _11 + _13;
  _15 = e_25(D) + _2;
  _16 = *_15;
  t_26 = _14 + _16;
  i_27 = i_32 + 1;
  if (n_19(D) > i_27)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 4> [local count: 118111600]:
  # t_31 = PHI <t_26(3), 0(2)>
  return t_31;

}



;; Function p6 (p6, funcdef_no=5, decl_uid=4495, cgraph_uid=6, symbol_order=5)

unsigned int p6 (unsigned int a, unsigned int b, unsigned int c, unsigned int d)
{
  unsigned int _1;
  unsigned int _2;
  unsigned int _7;

  <bb 2> [local count: 1073741824]:
  _1 = a_3(D) + b_4(D);
  _2 = _1 - d_5(D);
  _7 = _2 - c_6(D);
  return _7;

}



;; Function p7 (p7, funcdef_no=6, decl_uid=4499, cgraph_uid=7, symbol_order=6)

unsigned int p7 (unsigned int * a, unsigned int x)
{
  unsigned int _1;
  unsigned int _2;
  unsigned int _3;
  unsigned int _4;
  unsigned int _5;
  unsigned int _6;
  unsigned int _7;
  unsigned int _8;
  unsigned int _9;
  unsigned int _10;
  unsigned int _11;
  unsigned int _12;
  unsigned int _13;
  unsigned int _14;
  unsigned int _18;

  <bb 2> [local count: 1073741824]:
  _1 = *a_16(D);
  _2 = MEM[(unsigned int *)a_16(D) + 4B];
  _3 = _1 + _2;
  _4 = _3 + x_17(D);
  _5 = MEM[(unsigned int *)a_16(D) + 8B];
  _6 = _4 + _5;
  _7 = MEM[(unsigned int *)a_16(D) + 12B];
  _8 = _6 + _7;
  _9 = MEM[(unsigned int *)a_16(D) + 16B];
  _10 = _8 + _9;
  _11 = MEM[(unsigned int *)a_16(D) + 20B];
  _12 = _10 + _11;
  _13 = MEM[(unsigned int *)a_16(D) + 24B];
  _14 = _12 + _13;
  _18 = _14 + 3;
  return _18;

}



;; Function p8 (p8, funcdef_no=7, decl_uid=4506, cgraph_uid=8, symbol_order=7)

unsigned int p8 (unsigned int * a, unsigned int * b, unsigned int * c, unsigned int * d, int n)
{
  int i;
  unsigned int u;
  unsigned int s;
  unsigned int _1;
  long unsigned int _2;
  long unsigned int _3;
  unsigned int * _4;
  unsigned int _5;
  unsigned int _6;
  unsigned int * _7;
  unsigned int _8;
  unsigned int _9;
  unsigned int * _10;
  unsigned int _11;
  unsigned int _12;
  unsigned int * _13;
  unsigned int _14;

  <bb 2> [local count: 118111600]:
  if (n_18(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 3> [local count: 955630224]:
  # s_30 = PHI <s_24(3), 0(2)>
  # u_32 = PHI <u_25(3), 1(2)>
  # i_33 = PHI <i_26(3), 0(2)>
  _1 = s_30 + u_32;
  _2 = (long unsigned int) i_33;
  _3 = _2 * 4;
  _4 = a_20(D) + _3;
  _5 = *_4;
  _6 = _1 + _5;
  _7 = b_21(D) + _3;
  _8 = *_7;
  _9 = _6 + _8;
  _10 = c_22(D) + _3;
  _11 = *_10;
  _12 = _9 + _11;
  _13 = d_23(D) + _3;
  _14 = *_13;
  s_24 = _12 + _14;
  u_25 = u_32 * 3;
  i_26 = i_33 + 1;
  if (n_18(D) > i_26)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 4> [local count: 118111600]:
  # s_31 = PHI <s_24(3), 0(2)>
  return s_31;

}



;; Function p9 (p9, funcdef_no=8, decl_uid=4521, cgraph_uid=9, symbol_order=8)

unsigned int p9 (unsigned int * a, unsigned int * b, unsigned int * c, unsigned int * d, unsigned int * e, int n)
{
  int i;
  unsigned int t;
  unsigned int s;
  unsigned int _1;
  long unsigned int _2;
  long unsigned int _3;
  unsigned int * _4;
  unsigned int _5;
  unsigned int _6;
  unsigned int * _7;
  unsigned int _8;
  unsigned int _9;
  unsigned int * _10;
  unsigned int _11;
  unsigned int _12;
  unsigned int * _13;
  unsigned int _14;
  unsigned int * _15;

  <bb 2> [local count: 118111600]:
  if (n_19(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 3> [local count: 955630224]:
  # s_32 = PHI <s_25(3), 0(2)>
  # t_34 = PHI <t_27(3), 0(2)>
  # i_35 = PHI <i_28(3), 0(2)>
  _1 = s_32 + t_34;
  _2 = (long unsigned int) i_35;
  _3 = _2 * 4;
  _4 = a_21(D) + _3;
  _5 = *_4;
  _6 = _1 + _5;
  _7 = b_22(D) + _3;
  _8 = *_7;
  _9 = _6 + _8;
  _10 = c_23(D) + _3;
  _11 = *_10;
  _12 = _9 + _11;
  _13 = d_24(D) + _3;
  _14 = *_13;
  s_25 = _12 + _14;
  _15 = e_26(D) + _3;
  t_27 = *_15;
  i_28 = i_35 + 1;
  if (n_19(D) > i_28)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 4> [local count: 118111600]:
  # s_33 = PHI <s_25(3), 0(2)>
  return s_33;

}


