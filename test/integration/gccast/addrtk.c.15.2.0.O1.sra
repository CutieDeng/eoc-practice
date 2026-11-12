
;; Function u1 (u1, funcdef_no=0, decl_uid=4464, cgraph_uid=1, symbol_order=0)

int u1 (int f)
{
  <bb 2> [local count: 1073741824]:
  g (5);
  return 5;

}



;; Function u2 (u2, funcdef_no=1, decl_uid=4469, cgraph_uid=2, symbol_order=1)

int u2 (int f)
{
  int _3;

  <bb 2> [local count: 1073741824]:
  _3 = f_2(D) + 1;
  return _3;

}



;; Function u3 (u3, funcdef_no=2, decl_uid=4474, cgraph_uid=3, symbol_order=2)

int u3 (int x)
{
  int _1;

  <bb 2> [local count: 1073741824]:
  _1 = x_3(D) + 1;
  return _1;

}



;; Function u4 (u4, funcdef_no=3, decl_uid=4478, cgraph_uid=4, symbol_order=3)

int u4 (int n)
{
  int i;
  int s;
  int _1;

  <bb 2> [local count: 118111600]:
  if (n_5(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 3> [local count: 955630224]:
  # i_13 = PHI <i_7(3), 0(2)>
  # s_16 = PHI <_1(3), 0(2)>
  _1 = i_13 + s_16;
  g (i_13);
  i_7 = i_13 + 1;
  if (n_5(D) > i_7)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 4> [local count: 118111600]:
  # s_17 = PHI <_1(3), 0(2)>
  return s_17;

}



;; Function u5 (u5, funcdef_no=4, decl_uid=4492, cgraph_uid=5, symbol_order=4)

int u5 (int f, int i)
{
  int arr[4];
  int _1;
  int _2;
  int _8;

  <bb 2> [local count: 1073741824]:
  MEM[(int *)&arr] = f_4(D);
  _1 = f_4(D) + 1;
  MEM[(int *)&arr + 4B] = _1;
  _2 = i_7(D) & 1;
  _8 = arr[_2];
  arr ={v} {CLOBBER(eos)};
  return _8;

}



;; Function u6 (u6, funcdef_no=5, decl_uid=4497, cgraph_uid=6, symbol_order=5)

Has partial defs: a
int u6 (int f)
{
  int a;
  char _1;
  int _6;

  <bb 2> [local count: 1073741824]:
  a = 0;
  _1 = (char) f_4(D);
  MEM[(char *)&a] = _1;
  _6 = a;
  a ={v} {CLOBBER(eos)};
  return _6;

}



;; Function u7 (u7, funcdef_no=6, decl_uid=4505, cgraph_uid=8, symbol_order=7)

int u7 (int f)
{
  int a;

  <bb 2> [local count: 1073741824]:
  gp = &a;
  a ={v} {CLOBBER(eos)};
  return f_2(D);

}



;; Function u8 (u8, funcdef_no=7, decl_uid=4509, cgraph_uid=9, symbol_order=8)

int u8 (int f)
{
  int a;
  int _5;

  <bb 2> [local count: 1073741824]:
  a = f_2(D);
  g2 (&a);
  _5 = a;
  a ={v} {CLOBBER(eos)};
  return _5;

}



;; Function u9 (u9, funcdef_no=8, decl_uid=4514, cgraph_uid=10, symbol_order=9)

int u9 (int f)
{
  char _1;
  int _4;

  <bb 2> [local count: 1073741824]:
  _1 = BIT_FIELD_REF <f_3(D), 8, 0>;
  _4 = (int) _1;
  return _4;

}


