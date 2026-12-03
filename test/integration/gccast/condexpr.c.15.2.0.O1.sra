
;; Function c1 (c1, funcdef_no=0, decl_uid=4465, cgraph_uid=1, symbol_order=0)

void c1 (unsigned int a, unsigned int * p)
{
  unsigned int v;
  unsigned int t;
  int k;
  unsigned int prev;
  _Bool _1;
  _Bool _2;
  _Bool _3;
  long unsigned int _4;
  long unsigned int _5;
  unsigned int * _6;

  <bb 2> [local count: 357878152]:

  <bb 3> [local count: 715863672]:
  # prev_22 = PHI <v_9(7), 2(2)>
  # k_23 = PHI <k_18(7), 0(2)>
  t_14 = a_13(D) + 4294967292;
  if (t_14 <= 9)
    goto <bb 5>; [50.00%]
  else
    goto <bb 4>; [50.00%]

  <bb 4> [local count: 357931836]:

  <bb 5> [local count: 715863672]:
  # v_9 = PHI <a_13(D)(3), 0(4)>
  _1 = k_23 == 1;
  _2 = prev_22 == 2;
  _3 = _1 & _2;
  if (_3 != 0)
    goto <bb 6>; [33.00%]
  else
    goto <bb 7>; [67.00%]

  <bb 6> [local count: 236235011]:
  g (0);

  <bb 7> [local count: 715863673]:
  _4 = (long unsigned int) k_23;
  _5 = _4 * 4;
  _6 = p_16(D) + _5;
  *_6 = v_9;
  k_18 = k_23 + 1;
  if (k_18 <= 1)
    goto <bb 3>; [50.01%]
  else
    goto <bb 8>; [49.99%]

  <bb 8> [local count: 357878152]:
  return;

}



;; Function c2 (c2, funcdef_no=1, decl_uid=4477, cgraph_uid=2, symbol_order=1)

void c2 (unsigned int a, unsigned int * p)
{
  unsigned int v;
  unsigned int t;
  int k;
  unsigned int prev;
  _Bool _1;
  _Bool _2;
  _Bool _3;
  long unsigned int _4;
  long unsigned int _5;
  unsigned int * _6;

  <bb 2> [local count: 357878152]:

  <bb 3> [local count: 715863672]:
  # prev_22 = PHI <v_9(7), 7(2)>
  # k_23 = PHI <k_18(7), 0(2)>
  t_14 = a_13(D) + 4294967292;
  if (t_14 <= 9)
    goto <bb 5>; [50.00%]
  else
    goto <bb 4>; [50.00%]

  <bb 4> [local count: 357931836]:

  <bb 5> [local count: 715863672]:
  # v_9 = PHI <0(3), a_13(D)(4)>
  _1 = k_23 == 1;
  _2 = prev_22 == 7;
  _3 = _1 & _2;
  if (_3 != 0)
    goto <bb 6>; [33.00%]
  else
    goto <bb 7>; [67.00%]

  <bb 6> [local count: 236235011]:
  g (0);

  <bb 7> [local count: 715863673]:
  _4 = (long unsigned int) k_23;
  _5 = _4 * 4;
  _6 = p_16(D) + _5;
  *_6 = v_9;
  k_18 = k_23 + 1;
  if (k_18 <= 1)
    goto <bb 3>; [50.01%]
  else
    goto <bb 8>; [49.99%]

  <bb 8> [local count: 357878152]:
  return;

}



;; Function d1 (d1, funcdef_no=2, decl_uid=4489, cgraph_uid=3, symbol_order=2)

void d1 (unsigned int a, unsigned int * p)
{
  unsigned int v;
  unsigned int t;
  int k;
  int j;
  unsigned int prev;
  unsigned int x;
  sizetype _1;
  sizetype _2;
  sizetype _3;
  unsigned int * _4;
  unsigned int _5;
  _Bool _6;
  _Bool _7;
  _Bool _8;
  long unsigned int _9;
  long unsigned int _10;
  unsigned int * _11;

  <bb 2> [local count: 214748368]:

  <bb 3> [local count: 858993456]:
  # x_36 = PHI <x_27(3), 0(2)>
  # j_38 = PHI <j_29(3), 0(2)>
  x_27 = x_36 + 1;
  _1 = (sizetype) j_38;
  _2 = _1 + 8;
  _3 = _2 * 4;
  _4 = p_24(D) + _3;
  *_4 = x_27;
  j_29 = j_38 + 1;
  if (j_29 <= 3)
    goto <bb 3>; [75.00%]
  else
    goto <bb 4>; [25.00%]

  <bb 4> [local count: 214748368]:
  # x_37 = PHI <x_27(3)>

  <bb 5> [local count: 429561163]:
  # prev_39 = PHI <v_16(9), 11(4)>
  # k_40 = PHI <k_26(9), 0(4)>
  _5 = x_37 + a_21(D);
  t_22 = _5 + 4294967288;
  if (t_22 <= 5)
    goto <bb 7>; [50.00%]
  else
    goto <bb 6>; [50.00%]

  <bb 6> [local count: 214780582]:

  <bb 7> [local count: 429561163]:
  # v_16 = PHI <a_21(D)(5), 0(6)>
  _6 = k_40 == 1;
  _7 = prev_39 == 11;
  _8 = _6 & _7;
  if (_8 != 0)
    goto <bb 8>; [33.00%]
  else
    goto <bb 9>; [67.00%]

  <bb 8> [local count: 141755183]:
  g (0);

  <bb 9> [local count: 429561164]:
  _9 = (long unsigned int) k_40;
  _10 = _9 * 4;
  _11 = p_24(D) + _10;
  *_11 = v_16;
  k_26 = k_40 + 1;
  if (k_26 <= 1)
    goto <bb 5>; [50.01%]
  else
    goto <bb 10>; [49.99%]

  <bb 10> [local count: 214748368]:
  return;

}



;; Function d2 (d2, funcdef_no=3, decl_uid=4507, cgraph_uid=4, symbol_order=3)

void d2 (unsigned int a, unsigned int * p)
{
  unsigned int v;
  unsigned int t;
  int k;
  int j;
  unsigned int prev;
  unsigned int x;
  sizetype _1;
  sizetype _2;
  sizetype _3;
  unsigned int * _4;
  unsigned int _5;
  _Bool _6;
  _Bool _7;
  _Bool _8;
  long unsigned int _9;
  long unsigned int _10;
  unsigned int * _11;

  <bb 2> [local count: 214748368]:

  <bb 3> [local count: 858993456]:
  # x_36 = PHI <x_27(3), 0(2)>
  # j_38 = PHI <j_29(3), 0(2)>
  x_27 = x_36 + 1;
  _1 = (sizetype) j_38;
  _2 = _1 + 8;
  _3 = _2 * 4;
  _4 = p_24(D) + _3;
  *_4 = x_27;
  j_29 = j_38 + 1;
  if (j_29 <= 3)
    goto <bb 3>; [75.00%]
  else
    goto <bb 4>; [25.00%]

  <bb 4> [local count: 214748368]:
  # x_37 = PHI <x_27(3)>

  <bb 5> [local count: 429561163]:
  # prev_39 = PHI <v_16(9), 7(4)>
  # k_40 = PHI <k_26(9), 0(4)>
  _5 = x_37 + a_21(D);
  t_22 = _5 + 4294967288;
  if (t_22 <= 5)
    goto <bb 7>; [50.00%]
  else
    goto <bb 6>; [50.00%]

  <bb 6> [local count: 214780582]:

  <bb 7> [local count: 429561163]:
  # v_16 = PHI <0(5), a_21(D)(6)>
  _6 = k_40 == 1;
  _7 = prev_39 == 7;
  _8 = _6 & _7;
  if (_8 != 0)
    goto <bb 8>; [33.00%]
  else
    goto <bb 9>; [67.00%]

  <bb 8> [local count: 141755183]:
  g (0);

  <bb 9> [local count: 429561164]:
  _9 = (long unsigned int) k_40;
  _10 = _9 * 4;
  _11 = p_24(D) + _10;
  *_11 = v_16;
  k_26 = k_40 + 1;
  if (k_26 <= 1)
    goto <bb 5>; [50.01%]
  else
    goto <bb 10>; [49.99%]

  <bb 10> [local count: 214748368]:
  return;

}



;; Function d3 (d3, funcdef_no=4, decl_uid=4525, cgraph_uid=5, symbol_order=4)

void d3 (unsigned int a, unsigned int * p)
{
  unsigned int v;
  unsigned int t;
  int k;
  int j;
  unsigned int prev;
  unsigned int x;
  sizetype _1;
  sizetype _2;
  sizetype _3;
  unsigned int * _4;
  unsigned int _5;
  _Bool _6;
  _Bool _7;
  _Bool _8;
  long unsigned int _9;
  long unsigned int _10;
  unsigned int * _11;

  <bb 2> [local count: 214748368]:

  <bb 3> [local count: 858993456]:
  # x_36 = PHI <x_27(3), 0(2)>
  # j_38 = PHI <j_29(3), 0(2)>
  x_27 = x_36 + 1;
  _1 = (sizetype) j_38;
  _2 = _1 + 8;
  _3 = _2 * 4;
  _4 = p_24(D) + _3;
  *_4 = x_27;
  j_29 = j_38 + 1;
  if (j_29 <= 3)
    goto <bb 3>; [75.00%]
  else
    goto <bb 4>; [25.00%]

  <bb 4> [local count: 214748368]:
  # x_37 = PHI <x_27(3)>

  <bb 5> [local count: 429561163]:
  # prev_39 = PHI <v_16(9), 40(4)>
  # k_40 = PHI <k_26(9), 0(4)>
  _5 = a_21(D) >> x_37;
  t_22 = _5 + x_37;
  if (t_22 <= 5)
    goto <bb 7>; [50.00%]
  else
    goto <bb 6>; [50.00%]

  <bb 6> [local count: 214780582]:

  <bb 7> [local count: 429561163]:
  # v_16 = PHI <a_21(D)(5), 0(6)>
  _6 = k_40 == 1;
  _7 = prev_39 == 40;
  _8 = _6 & _7;
  if (_8 != 0)
    goto <bb 8>; [33.00%]
  else
    goto <bb 9>; [67.00%]

  <bb 8> [local count: 141755183]:
  g (0);

  <bb 9> [local count: 429561164]:
  _9 = (long unsigned int) k_40;
  _10 = _9 * 4;
  _11 = p_24(D) + _10;
  *_11 = v_16;
  k_26 = k_40 + 1;
  if (k_26 <= 1)
    goto <bb 5>; [50.01%]
  else
    goto <bb 10>; [49.99%]

  <bb 10> [local count: 214748368]:
  return;

}



;; Function d5 (d5, funcdef_no=5, decl_uid=4544, cgraph_uid=6, symbol_order=5)

void d5 (unsigned int a, unsigned int b, unsigned int * p)
{
  unsigned int v;
  unsigned int t;
  int k;
  int j;
  unsigned int prev;
  unsigned int x;
  sizetype _1;
  sizetype _2;
  sizetype _3;
  unsigned int * _4;
  unsigned int _5;
  _Bool _6;
  _Bool _7;
  _Bool _8;
  long unsigned int _9;
  long unsigned int _10;
  unsigned int * _11;

  <bb 2> [local count: 214748368]:

  <bb 3> [local count: 858993456]:
  # x_37 = PHI <x_28(3), 0(2)>
  # j_39 = PHI <j_30(3), 0(2)>
  x_28 = x_37 + 1;
  _1 = (sizetype) j_39;
  _2 = _1 + 8;
  _3 = _2 * 4;
  _4 = p_25(D) + _3;
  *_4 = x_28;
  j_30 = j_39 + 1;
  if (j_30 <= 3)
    goto <bb 3>; [75.00%]
  else
    goto <bb 4>; [25.00%]

  <bb 4> [local count: 214748368]:
  # x_38 = PHI <x_28(3)>

  <bb 5> [local count: 429561163]:
  # prev_40 = PHI <v_16(9), 11(4)>
  # k_41 = PHI <k_27(9), 0(4)>
  _5 = x_38 + a_21(D);
  t_22 = _5 + 4294967288;
  if (t_22 < b_23(D))
    goto <bb 7>; [50.00%]
  else
    goto <bb 6>; [50.00%]

  <bb 6> [local count: 214780582]:

  <bb 7> [local count: 429561163]:
  # v_16 = PHI <a_21(D)(5), 0(6)>
  _6 = k_41 == 1;
  _7 = prev_40 == 11;
  _8 = _6 & _7;
  if (_8 != 0)
    goto <bb 8>; [33.00%]
  else
    goto <bb 9>; [67.00%]

  <bb 8> [local count: 141755183]:
  g (0);

  <bb 9> [local count: 429561164]:
  _9 = (long unsigned int) k_41;
  _10 = _9 * 4;
  _11 = p_25(D) + _10;
  *_11 = v_16;
  k_27 = k_41 + 1;
  if (k_27 <= 1)
    goto <bb 5>; [50.01%]
  else
    goto <bb 10>; [49.99%]

  <bb 10> [local count: 214748368]:
  return;

}



;; Function d6 (d6, funcdef_no=6, decl_uid=4562, cgraph_uid=7, symbol_order=6)

void d6 (unsigned int a, unsigned int * p)
{
  unsigned int v;
  unsigned int t;
  int k;
  int j;
  unsigned int prev;
  unsigned int x;
  sizetype _1;
  sizetype _2;
  sizetype _3;
  unsigned int * _4;
  unsigned int _5;
  _Bool _6;
  _Bool _7;
  _Bool _8;
  long unsigned int _9;
  long unsigned int _10;
  unsigned int * _11;

  <bb 2> [local count: 214748368]:

  <bb 3> [local count: 858993456]:
  # x_37 = PHI <x_28(3), 0(2)>
  # j_39 = PHI <j_30(3), 0(2)>
  x_28 = x_37 + 1;
  _1 = (sizetype) j_39;
  _2 = _1 + 8;
  _3 = _2 * 4;
  _4 = p_25(D) + _3;
  *_4 = x_28;
  j_30 = j_39 + 1;
  if (j_30 <= 3)
    goto <bb 3>; [75.00%]
  else
    goto <bb 4>; [25.00%]

  <bb 4> [local count: 214748368]:
  # x_38 = PHI <x_28(3)>

  <bb 5> [local count: 429561163]:
  # prev_40 = PHI <v_16(9), 11(4)>
  # k_41 = PHI <k_27(9), 0(4)>
  _5 = x_38 + a_21(D);
  t_22 = _5 + 4294967288;
  if (t_22 <= 5)
    goto <bb 7>; [50.00%]
  else
    goto <bb 6>; [50.00%]

  <bb 6> [local count: 214780582]:
  v_23 = a_21(D) + 20;

  <bb 7> [local count: 429561163]:
  # v_16 = PHI <a_21(D)(5), v_23(6)>
  _6 = k_41 == 1;
  _7 = prev_40 == 11;
  _8 = _6 & _7;
  if (_8 != 0)
    goto <bb 8>; [33.00%]
  else
    goto <bb 9>; [67.00%]

  <bb 8> [local count: 141755183]:
  g (0);

  <bb 9> [local count: 429561164]:
  _9 = (long unsigned int) k_41;
  _10 = _9 * 4;
  _11 = p_25(D) + _10;
  *_11 = v_16;
  k_27 = k_41 + 1;
  if (k_27 <= 1)
    goto <bb 5>; [50.01%]
  else
    goto <bb 10>; [49.99%]

  <bb 10> [local count: 214748368]:
  return;

}



;; Function d7 (d7, funcdef_no=7, decl_uid=4580, cgraph_uid=8, symbol_order=7)

void d7 (int a, int * p)
{
  int v;
  int t;
  int k;
  int j;
  int prev;
  int x;
  sizetype _1;
  sizetype _2;
  sizetype _3;
  int * _4;
  unsigned int t.0_5;
  unsigned int _6;
  _Bool _7;
  _Bool _8;
  _Bool _9;
  long unsigned int _10;
  long unsigned int _11;
  int * _12;

  <bb 2> [local count: 214748368]:

  <bb 3> [local count: 858993456]:
  # x_37 = PHI <x_28(3), 0(2)>
  # j_39 = PHI <j_30(3), 0(2)>
  x_28 = x_37 + 1;
  _1 = (sizetype) j_39;
  _2 = _1 + 8;
  _3 = _2 * 4;
  _4 = p_25(D) + _3;
  *_4 = x_28;
  j_30 = j_39 + 1;
  if (j_30 <= 3)
    goto <bb 3>; [75.00%]
  else
    goto <bb 4>; [25.00%]

  <bb 4> [local count: 214748368]:
  # x_38 = PHI <x_28(3)>

  <bb 5> [local count: 429561163]:
  # prev_40 = PHI <v_17(9), 11(4)>
  # k_41 = PHI <k_27(9), 0(4)>
  t_23 = x_38 * a_22(D);
  t.0_5 = (unsigned int) t_23;
  _6 = t.0_5 + 4294967295;
  if (_6 <= 35)
    goto <bb 7>; [50.00%]
  else
    goto <bb 6>; [50.00%]

  <bb 6> [local count: 214780582]:

  <bb 7> [local count: 429561163]:
  # v_17 = PHI <a_22(D)(5), 0(6)>
  _7 = k_41 == 1;
  _8 = prev_40 == 11;
  _9 = _7 & _8;
  if (_9 != 0)
    goto <bb 8>; [33.00%]
  else
    goto <bb 9>; [67.00%]

  <bb 8> [local count: 141755183]:
  g (0);

  <bb 9> [local count: 429561164]:
  _10 = (long unsigned int) k_41;
  _11 = _10 * 4;
  _12 = p_25(D) + _11;
  *_12 = v_17;
  k_27 = k_41 + 1;
  if (k_27 <= 1)
    goto <bb 5>; [50.01%]
  else
    goto <bb 10>; [49.99%]

  <bb 10> [local count: 214748368]:
  return;

}


