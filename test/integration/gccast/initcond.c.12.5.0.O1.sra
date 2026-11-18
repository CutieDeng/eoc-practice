
;; Function copy_bounded (copy_bounded, funcdef_no=0, decl_uid=3609, cgraph_uid=1, symbol_order=0)

long unsigned int copy_bounded (char * dst, const char * src, long unsigned int size)
{
  const char * q;
  char * p;
  long unsigned int n;
  char _1;
  long unsigned int _2;
  char * _3;
  char _4;
  char _26;
  char _31;
  long unsigned int _32;
  char _33;

  <bb 2> [local count: 114909494]:
  if (size_11(D) == 0)
    goto <bb 5>; [0.04%]
  else
    goto <bb 3>; [99.96%]

  <bb 3> [local count: 114863530]:
  _31 = *src_13(D);
  if (_31 != 0)
    goto <bb 4>; [94.50%]
  else
    goto <bb 8>; [5.50%]

  <bb 4> [local count: 108546036]:
  _32 = size_11(D) + 18446744073709551615;
  if (size_11(D) != 1)
    goto <bb 6>; [94.50%]
  else
    goto <bb 8>; [5.50%]

  <bb 5> [local count: 45964]:
  trap ();

  <bb 6> [local count: 958878294]:
  # _33 = PHI <_1(7), _31(4)>
  # n_34 = PHI <n_16(7), 0(4)>
  # p_38 = PHI <p_17(7), dst_12(D)(4)>
  # q_39 = PHI <q_18(7), src_13(D)(4)>
  *p_38 = _33;
  n_16 = n_34 + 1;
  p_17 = p_38 + 1;
  q_18 = q_39 + 1;
  _1 = *q_18;
  if (_1 != 0)
    goto <bb 7>; [94.50%]
  else
    goto <bb 8>; [5.50%]

  <bb 7> [local count: 906139989]:
  _2 = size_11(D) + 18446744073709551615;
  if (_2 > n_16)
    goto <bb 6>; [94.50%]
  else
    goto <bb 8>; [5.50%]

  <bb 8> [local count: 114863531]:
  # n_35 = PHI <n_16(6), n_16(7), 0(3), 0(4)>
  # q_40 = PHI <q_18(6), q_18(7), src_13(D)(3), src_13(D)(4)>
  _3 = dst_12(D) + n_35;
  *_3 = 0;
  q_25 = q_40 + 1;
  _26 = *q_40;
  if (_26 != 0)
    goto <bb 9>; [89.00%]
  else
    goto <bb 10>; [11.00%]

  <bb 9> [local count: 929350395]:
  # n_36 = PHI <n_21(9), n_35(8)>
  # q_43 = PHI <q_20(9), q_25(8)>
  n_21 = n_36 + 1;
  q_20 = q_43 + 1;
  _4 = *q_43;
  if (_4 != 0)
    goto <bb 9>; [89.00%]
  else
    goto <bb 10>; [11.00%]

  <bb 10> [local count: 114863531]:
  # n_37 = PHI <n_21(9), n_35(8)>
  return n_37;

}



;; Function above_min (above_min, funcdef_no=1, decl_uid=3622, cgraph_uid=2, symbol_order=1)

int above_min (unsigned int x)
{
  int iftmp.1_1;

  <bb 2> [local count: 1073741824]:
  if (x_2(D) != 0)
    goto <bb 4>; [50.00%]
  else
    goto <bb 3>; [50.00%]

  <bb 3> [local count: 536870913]:

  <bb 4> [local count: 1073741824]:
  # iftmp.1_1 = PHI <3(2), 5(3)>
  return iftmp.1_1;

}



;; Function below_max (below_max, funcdef_no=2, decl_uid=3626, cgraph_uid=3, symbol_order=2)

int below_max (unsigned char c, int k)
{
  int _1;
  int _4;

  <bb 2> [local count: 1073741824]:
  if (c_2(D) != 255)
    goto <bb 3>; [50.00%]
  else
    goto <bb 4>; [50.00%]

  <bb 3> [local count: 536870913]:
  _4 = k_3(D) + 1;

  <bb 4> [local count: 1073741824]:
  # _1 = PHI <_4(3), k_3(D)(2)>
  return _1;

}



;; Function guarded (guarded, funcdef_no=3, decl_uid=3630, cgraph_uid=4, symbol_order=3)

int guarded (int * a, int m)
{
  int i;
  int s;
  long unsigned int _1;
  long unsigned int _2;
  int * _3;
  int _4;

  <bb 2> [local count: 236223200]:
  if (m_8(D) > 2)
    goto <bb 3>; [50.00%]
  else
    goto <bb 5>; [50.00%]

  <bb 3> [local count: 118111600]:
  if (m_8(D) > 2)
    goto <bb 4>; [89.00%]
  else
    goto <bb 5>; [11.00%]

  <bb 4> [local count: 955630225]:
  # s_15 = PHI <s_11(4), 0(3)>
  # i_16 = PHI <i_12(4), 2(3)>
  _1 = (long unsigned int) i_16;
  _2 = _1 * 4;
  _3 = a_9(D) + _2;
  _4 = *_3;
  s_11 = _4 + s_15;
  i_12 = i_16 + 1;
  if (m_8(D) > i_12)
    goto <bb 4>; [89.00%]
  else
    goto <bb 5>; [11.00%]

  <bb 5> [local count: 236223200]:
  # s_6 = PHI <0(2), s_11(4), 0(3)>
  return s_6;

}



;; Function zero_tail (zero_tail, funcdef_no=4, decl_uid=3640, cgraph_uid=5, symbol_order=4)

void zero_tail (char * a, long unsigned int m)
{
  long unsigned int i;
  char * _1;

  <bb 2> [local count: 236223200]:
  if (m_5(D) > 5)
    goto <bb 3>; [50.00%]
  else
    goto <bb 5>; [50.00%]

  <bb 3> [local count: 118111600]:
  *a_7(D) = 1;
  if (m_5(D) > 6)
    goto <bb 4>; [89.00%]
  else
    goto <bb 5>; [11.00%]

  <bb 4> [local count: 955630225]:
  # i_13 = PHI <i_10(4), 6(3)>
  _1 = a_7(D) + i_13;
  *_1 = 0;
  i_10 = i_13 + 1;
  if (m_5(D) > i_10)
    goto <bb 4>; [89.00%]
  else
    goto <bb 5>; [11.00%]

  <bb 5> [local count: 236223200]:
  return;

}


