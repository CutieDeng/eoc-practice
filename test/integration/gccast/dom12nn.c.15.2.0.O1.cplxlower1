
;; Function step (step, funcdef_no=1, decl_uid=4483, cgraph_uid=2, symbol_order=1)

void step (int k)
{
  int * q;
  int i;
  int n;
  struct fr * f;
  int _7;
  double _12;
  double _13;
  long unsigned int _15;
  long unsigned int _16;
  int * _17;
  int _18;
  double _19;
  double _20;
  double _21;
  int _23;
  struct fr * _24;

  <bb 2> [local count: 1073741824]:
  f_4 = get ();
  n_5 = f_4->n;
  if (k_6(D) > 3)
    goto <bb 6>; [17.38%]
  else
    goto <bb 3>; [82.62%]

  <bb 3> [local count: 887125497]:
  q_11 = f_4->data;
  _7 = f_4->n;
  if (_7 > 0)
    goto <bb 4>; [89.00%]
  else
    goto <bb 5>; [11.00%]

  <bb 4> [local count: 7177651795]:
  # i_31 = PHI <i_22(4), 0(3)>
  _12 = f_4->t;
  _13 = _12 * 1.0e+2;
  _15 = (long unsigned int) i_31;
  _16 = _15 * 4;
  _17 = q_11 + _16;
  _18 = (int) _13;
  *_17 = _18;
  _19 = f_4->t;
  _20 = f_4->dt;
  _21 = _19 + _20;
  f_4->t = _21;
  i_22 = i_31 + 1;
  _23 = f_4->n;
  if (i_22 < _23)
    goto <bb 4>; [89.00%]
  else
    goto <bb 5>; [11.00%]

  <bb 5> [local count: 887125497]:
  sink (k_6(D));

  <bb 6> [local count: 1073741824]:
  # _24 = PHI <0B(2), f_4(5)>
  if (_24 != 0B)
    goto <bb 7>; [53.47%]
  else
    goto <bb 8>; [46.53%]

  <bb 7> [local count: 574129752]:
  other (_24);

  <bb 8> [local count: 1073741824]:
  sink (n_5);
  return;

}


