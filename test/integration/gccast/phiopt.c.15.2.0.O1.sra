
;; Function e0 (e0, funcdef_no=0, decl_uid=4464, cgraph_uid=1, symbol_order=0)

int e0 (int * p, int n, int c)
{
  int s;
  int i;
  long unsigned int _1;
  long unsigned int _2;
  int * _3;
  int _4;
  _Bool _7;
  int _9;

  <bb 2> [local count: 118111600]:
  _7 = c_8(D) != 0;
  _9 = (int) _7;
  if (_9 < n_10(D))
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 3> [local count: 955630224]:
  # i_17 = PHI <i_14(3), _9(2)>
  # s_18 = PHI <s_13(3), 0(2)>
  _1 = (long unsigned int) i_17;
  _2 = _1 * 4;
  _3 = p_12(D) + _2;
  _4 = *_3;
  s_13 = _4 + s_18;
  i_14 = i_17 + 1;
  if (n_10(D) > i_14)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 4> [local count: 118111600]:
  # s_19 = PHI <s_13(3), 0(2)>
  return s_19;

}



;; Function p9 (p9, funcdef_no=1, decl_uid=4472, cgraph_uid=2, symbol_order=1)

int p9 (int c)
{
  int i;
  _Bool _4;
  int _5;

  <bb 2> [local count: 1073741824]:
  _4 = c_2(D) != 0;
  _5 = (int) _4;
  return _5;

}



;; Function q9 (q9, funcdef_no=2, decl_uid=4476, cgraph_uid=3, symbol_order=2)

int q9 (int c)
{
  int i;
  _Bool _5;
  int _6;

  <bb 2> [local count: 1073741824]:
  _5 = c_2(D) == 0;
  _6 = (int) _5;
  return _6;

}



;; Function b9 (b9, funcdef_no=3, decl_uid=4480, cgraph_uid=4, symbol_order=3)

_Bool b9 (int c)
{
  _Bool r;
  _Bool _4;

  <bb 2> [local count: 1073741824]:
  _4 = c_2(D) > 3;
  return _4;

}



;; Function n9 (n9, funcdef_no=4, decl_uid=4485, cgraph_uid=5, symbol_order=4)

int n9 (int c, int x)
{
  int r;

  <bb 2> [local count: 1073741824]:
  if (c_3(D) != 0)
    goto <bb 3>; [50.00%]
  else
    goto <bb 4>; [50.00%]

  <bb 3> [local count: 536870912]:
  r_4 = x_2(D) + 1;

  <bb 4> [local count: 1073741824]:
  # r_1 = PHI <x_2(D)(2), r_4(3)>
  return r_1;

}


