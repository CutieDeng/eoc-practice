
;; Function copy_bounded (copy_bounded, funcdef_no=0, decl_uid=4466, cgraph_uid=1, symbol_order=0)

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
  char _32;

  <bb 2> [local count: 114909494]:
  if (size_11(D) == 0)
    goto <bb 4>; [0.04%]
  else
    goto <bb 3>; [99.96%]

  <bb 3> [local count: 114863530]:
  _31 = *src_13(D);
  if (_31 != 0)
    goto <bb 6>; [94.50%]
  else
    goto <bb 7>; [5.50%]

  <bb 4> [local count: 45964]:
  trap ();

  <bb 5> [local count: 958878294]:
  *p_37 = _32;
  n_16 = n_33 + 1;
  p_17 = p_37 + 1;
  q_18 = q_38 + 1;
  _1 = *q_18;
  if (_1 != 0)
    goto <bb 6>; [94.50%]
  else
    goto <bb 7>; [5.50%]

  <bb 6> [local count: 1014686024]:
  # _32 = PHI <_1(5), _31(3)>
  # n_33 = PHI <n_16(5), 0(3)>
  # p_37 = PHI <p_17(5), dst_12(D)(3)>
  # q_38 = PHI <q_18(5), src_13(D)(3)>
  _2 = size_11(D) + 18446744073709551615;
  if (_2 > n_33)
    goto <bb 5>; [94.50%]
  else
    goto <bb 7>; [5.50%]

  <bb 7> [local count: 114863531]:
  # n_34 = PHI <n_16(5), n_33(6), 0(3)>
  # q_39 = PHI <q_18(5), q_38(6), src_13(D)(3)>
  _3 = dst_12(D) + n_34;
  *_3 = 0;
  q_25 = q_39 + 1;
  _26 = *q_39;
  if (_26 != 0)
    goto <bb 8>; [89.00%]
  else
    goto <bb 9>; [11.00%]

  <bb 8> [local count: 929350394]:
  # n_35 = PHI <n_21(8), n_34(7)>
  # q_42 = PHI <q_20(8), q_25(7)>
  n_21 = n_35 + 1;
  q_20 = q_42 + 1;
  _4 = *q_42;
  if (_4 != 0)
    goto <bb 8>; [89.00%]
  else
    goto <bb 9>; [11.00%]

  <bb 9> [local count: 114863531]:
  # n_36 = PHI <n_21(8), n_34(7)>
  return n_36;

}



;; Function above_min (above_min, funcdef_no=1, decl_uid=4479, cgraph_uid=2, symbol_order=1)

int above_min (unsigned int x)
{
  int _1;

  <bb 2> [local count: 1073741824]:
  if (x_2(D) != 0)
    goto <bb 4>; [50.00%]
  else
    goto <bb 3>; [50.00%]

  <bb 3> [local count: 536870912]:

  <bb 4> [local count: 1073741824]:
  # _1 = PHI <5(3), 3(2)>
  return _1;

}



;; Function below_max (below_max, funcdef_no=2, decl_uid=4483, cgraph_uid=3, symbol_order=2)

int below_max (unsigned char c, int k)
{
  int _1;
  int _4;

  <bb 2> [local count: 1073741824]:
  if (c_2(D) != 255)
    goto <bb 3>; [50.00%]
  else
    goto <bb 4>; [50.00%]

  <bb 3> [local count: 536870912]:
  _4 = k_3(D) + 1;

  <bb 4> [local count: 1073741824]:
  # _1 = PHI <_4(3), k_3(D)(2)>
  return _1;

}



;; Function guarded (guarded, funcdef_no=3, decl_uid=4487, cgraph_uid=4, symbol_order=3)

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
    goto <bb 4>; [50.00%]

  <bb 3> [local count: 955630224]:
  # s_15 = PHI <s_11(3), 0(2)>
  # i_16 = PHI <i_12(3), 2(2)>
  _1 = (long unsigned int) i_16;
  _2 = _1 * 4;
  _3 = a_9(D) + _2;
  _4 = *_3;
  s_11 = _4 + s_15;
  i_12 = i_16 + 1;
  if (m_8(D) > i_12)
    goto <bb 3>; [87.64%]
  else
    goto <bb 4>; [12.36%]

  <bb 4> [local count: 236223200]:
  # s_6 = PHI <0(2), s_11(3)>
  return s_6;

}



;; Function zero_tail (zero_tail, funcdef_no=4, decl_uid=4497, cgraph_uid=5, symbol_order=4)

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

  <bb 4> [local count: 955630224]:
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


