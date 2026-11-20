
;; Function rows (rows, funcdef_no=0, decl_uid=3610, cgraph_uid=1, symbol_order=0)

void rows (const int * m, int n)
{
  int k;
  int s;
  int r;
  int _1;
  int _2;
  long unsigned int _3;
  long unsigned int _4;
  const int * _5;
  int _6;

  <bb 2> [local count: 26541933]:
  if (n_12(D) > 0)
    goto <bb 5>; [89.00%]
  else
    goto <bb 6>; [11.00%]

  <bb 3> [local count: 858993457]:
  # s_23 = PHI <s_16(3), 0(5)>
  # k_25 = PHI <k_17(3), 0(5)>
  _1 = r_22 * 4;
  _2 = _1 + k_25;
  _3 = (long unsigned int) _2;
  _4 = _3 * 4;
  _5 = m_15(D) + _4;
  _6 = *_5;
  s_16 = _6 + s_23;
  k_17 = k_25 + 1;
  if (k_17 <= 3)
    goto <bb 3>; [80.00%]
  else
    goto <bb 4>; [20.00%]

  <bb 4> [local count: 214748368]:
  # s_24 = PHI <s_16(3)>
  use (s_24);
  r_14 = r_22 + 1;
  if (n_12(D) > r_14)
    goto <bb 5>; [89.00%]
  else
    goto <bb 6>; [11.00%]

  <bb 5> [local count: 214748368]:
  # r_22 = PHI <r_14(4), 0(2)>
  goto <bb 3>; [100.00%]

  <bb 6> [local count: 26541933]:
  return;

}



;; Function plane (plane, funcdef_no=1, decl_uid=3627, cgraph_uid=2, symbol_order=1)

void plane (unsigned char * d, int ls, int w, int h)
{
  int x;
  int y;
  int i;
  unsigned char _1;
  unsigned char _2;
  unsigned char _3;
  unsigned char _4;
  unsigned char _5;
  int _6;
  int _7;
  sizetype _8;
  unsigned char * _9;
  unsigned char _10;

  <bb 2> [local count: 291842]:
  goto <bb 7>; [100.00%]

  <bb 3> [local count: 955630226]:
  # x_35 = PHI <x_26(3), 0(5)>
  _1 = (unsigned char) x_35;
  _2 = (unsigned char) y_34;
  _3 = _1 + _2;
  _4 = (unsigned char) i_33;
  _5 = _4 * 3;
  _6 = y_34 * ls_24(D);
  _7 = _6 + x_35;
  _8 = (sizetype) _7;
  _9 = d_19(D) + _8;
  _10 = _3 + _5;
  *_9 = _10;
  x_26 = x_35 + 1;
  if (w_22(D) > x_26)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 4> [local count: 118111600]:
  y_23 = y_34 + 1;
  if (h_18(D) > y_23)
    goto <bb 5>; [89.00%]
  else
    goto <bb 6>; [11.00%]

  <bb 5> [local count: 118111600]:
  # y_34 = PHI <y_23(4), 0(7)>
  if (w_22(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 6> [local count: 14598063]:
  sink (d_19(D));
  i_21 = i_33 + 1;
  if (i_21 <= 49)
    goto <bb 7>; [98.04%]
  else
    goto <bb 8>; [1.96%]

  <bb 7> [local count: 14598063]:
  # i_33 = PHI <i_21(6), 0(2)>
  if (h_18(D) > 0)
    goto <bb 5>; [89.00%]
  else
    goto <bb 6>; [11.00%]

  <bb 8> [local count: 291842]:
  return;

}



;; Function cols (cols, funcdef_no=2, decl_uid=3647, cgraph_uid=3, symbol_order=2)

long int cols (const long int * m, long int n, long int stride)
{
  long int r;
  long int c;
  long int t;
  long int _1;
  long int _2;
  long unsigned int _3;
  long unsigned int _4;
  const long int * _5;
  long int _6;

  <bb 2> [local count: 14744044]:
  if (n_11(D) > 0)
    goto <bb 5>; [89.00%]
  else
    goto <bb 6>; [11.00%]

  <bb 3> [local count: 954449105]:
  # t_22 = PHI <t_16(3), t_25(5)>
  # r_27 = PHI <r_17(3), 0(5)>
  _1 = r_27 * stride_14(D);
  _2 = _1 + c_26;
  _3 = (long unsigned int) _2;
  _4 = _3 * 8;
  _5 = m_15(D) + _4;
  _6 = *_5;
  t_16 = _6 + t_22;
  r_17 = r_27 + 1;
  if (r_17 <= 7)
    goto <bb 3>; [88.89%]
  else
    goto <bb 4>; [11.11%]

  <bb 4> [local count: 119292720]:
  # t_23 = PHI <t_16(3)>
  c_13 = c_26 + 1;
  if (n_11(D) > c_13)
    goto <bb 5>; [89.00%]
  else
    goto <bb 6>; [11.00%]

  <bb 5> [local count: 119292720]:
  # t_25 = PHI <t_23(4), 0(2)>
  # c_26 = PHI <c_13(4), 0(2)>
  goto <bb 3>; [100.00%]

  <bb 6> [local count: 14744044]:
  # t_24 = PHI <t_23(4), 0(2)>
  return t_24;

}


