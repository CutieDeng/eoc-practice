
;; Function append (append, funcdef_no=0, decl_uid=4466, cgraph_uid=1, symbol_order=0)

long unsigned int append (char * dst, const char * src, long unsigned int size)
{
  char * p;
  long unsigned int len;
  char _1;
  long unsigned int _2;
  char * _3;
  char _23;
  char _24;

  <bb 2> [local count: 114863530]:
  len_10 = strlen (dst_9(D));
  p_11 = dst_9(D) + len_10;
  _23 = *src_12(D);
  if (_23 != 0)
    goto <bb 4>; [94.50%]
  else
    goto <bb 5>; [5.50%]

  <bb 3> [local count: 958878295]:
  src_14 = src_25 + 1;
  p_15 = p_28 + 1;
  *p_28 = _24;
  len_17 = len_26 + 1;
  _1 = *src_14;
  if (_1 != 0)
    goto <bb 4>; [94.50%]
  else
    goto <bb 5>; [5.50%]

  <bb 4> [local count: 1014686025]:
  # _24 = PHI <_1(3), _23(2)>
  # src_25 = PHI <src_14(3), src_12(D)(2)>
  # len_26 = PHI <len_17(3), len_10(2)>
  # p_28 = PHI <p_15(3), p_11(2)>
  _2 = size_13(D) + 18446744073709551615;
  if (_2 > len_26)
    goto <bb 3>; [94.50%]
  else
    goto <bb 5>; [5.50%]

  <bb 5> [local count: 114863531]:
  # len_27 = PHI <len_17(3), len_26(4), len_10(2)>
  _3 = dst_9(D) + len_27;
  *_3 = 0;
  return len_27;

}



;; Function both (both, funcdef_no=1, decl_uid=4475, cgraph_uid=2, symbol_order=1)

long unsigned int both (const char * s, int f)
{
  long unsigned int n;
  const char * _1;
  long unsigned int _8;

  <bb 2> [local count: 1073741824]:
  if (f_3(D) != 0)
    goto <bb 3>; [50.00%]
  else
    goto <bb 4>; [50.00%]

  <bb 3> [local count: 536870912]:
  n_7 = strlen (s_4(D));
  goto <bb 5>; [100.00%]

  <bb 4> [local count: 536870912]:
  _1 = s_4(D) + 1;
  n_6 = strlen (_1);

  <bb 5> [local count: 1073741824]:
  # n_2 = PHI <n_7(3), n_6(4)>
  _8 = n_2 + 1;
  return _8;

}



;; Function offset2 (offset2, funcdef_no=2, decl_uid=4481, cgraph_uid=3, symbol_order=2)

char * offset2 (char * p, long unsigned int a, long unsigned int b)
{
  char * _4;
  long unsigned int _6;

  <bb 2> [local count: 1073741824]:
  _6 = a_2(D) + b_3(D);
  _4 = p_1(D) + _6;
  return _4;

}



;; Function offset2used (offset2used, funcdef_no=3, decl_uid=4488, cgraph_uid=4, symbol_order=3)

char * offset2used (char * p, long unsigned int a, long unsigned int b, char * * o)
{
  char * q;
  char * _8;

  <bb 2> [local count: 1073741824]:
  q_3 = p_1(D) + a_2(D);
  *o_5(D) = q_3;
  _8 = q_3 + b_7(D);
  return _8;

}



;; Function pick (pick, funcdef_no=4, decl_uid=4494, cgraph_uid=5, symbol_order=4)

long unsigned int pick (const char * a, const char * b, int f)
{
  const char * s;
  long unsigned int _6;

  <bb 2> [local count: 1073741824]:
  if (f_2(D) != 0)
    goto <bb 4>; [50.00%]
  else
    goto <bb 3>; [50.00%]

  <bb 3> [local count: 536870912]:

  <bb 4> [local count: 1073741824]:
  # s_1 = PHI <a_4(D)(2), b_3(D)(3)>
  _6 = strlen (s_1);
  return _6;

}


