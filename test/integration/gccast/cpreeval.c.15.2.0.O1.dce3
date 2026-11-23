
;; Function set_tb (set_tb, funcdef_no=0, decl_uid=4476, cgraph_uid=1, symbol_order=0)

void set_tb (struct ctx * c, int k)
{
  int _1;
  int _2;
  int _3;

  <bb 2> [local count: 1073741824]:
  _1 = c_6(D)->rate;
  c_6(D)->tb.a = 1;
  c_6(D)->tb.b = _1;
  if (k_9(D) != 0)
    goto <bb 3>; [50.00%]
  else
    goto <bb 4>; [50.00%]

  <bb 3> [local count: 536870912]:
  _2 = c_6(D)->flags;
  _3 = _2 | 4;
  c_6(D)->flags = _3;

  <bb 4> [local count: 1073741824]:
  return;

}



;; Function set_q (set_q, funcdef_no=1, decl_uid=4481, cgraph_uid=2, symbol_order=1)

void set_q (struct ctx * c, int v)
{
  <bb 2> [local count: 1073741824]:
  c_2(D)->q = {};
  c_2(D)->q.b = v_4(D);
  return;

}



;; Function pick_rate (pick_rate, funcdef_no=2, decl_uid=4486, cgraph_uid=3, symbol_order=2)

void pick_rate (struct ctx * c, const int * const * rates)
{
  int i;
  const int * _1;
  int _2;
  const int * _3;
  long unsigned int _4;
  long unsigned int _5;
  const int * _6;
  int _7;
  const int * _20;
  int _24;
  int _25;

  <bb 2> [local count: 168730857]:
  _1 = *rates_13(D);
  if (_1 != 0B)
    goto <bb 3>; [70.00%]
  else
    goto <bb 7>; [30.00%]

  <bb 3> [local count: 118111600]:
  _2 = *_1;
  c_14(D)->rate = _2;
  _20 = *rates_13(D);
  _24 = *_20;
  if (_24 != 0)
    goto <bb 4>; [89.00%]
  else
    goto <bb 7>; [11.00%]

  <bb 4> [local count: 955630225]:
  # _25 = PHI <_7(6), _24(3)>
  # i_26 = PHI <i_17(6), 0(3)>
  if (_25 == 44100)
    goto <bb 5>; [34.00%]
  else
    goto <bb 6>; [66.00%]

  <bb 5> [local count: 324914280]:
  c_14(D)->rate = 44100;

  <bb 6> [local count: 955630226]:
  i_17 = i_26 + 1;
  _3 = *rates_13(D);
  _4 = (long unsigned int) i_17;
  _5 = _4 * 4;
  _6 = _3 + _5;
  _7 = *_6;
  if (_7 != 0)
    goto <bb 4>; [89.00%]
  else
    goto <bb 7>; [11.00%]

  <bb 7> [local count: 168730857]:
  return;

}


