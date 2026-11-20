
;; Function frames (frames, funcdef_no=0, decl_uid=4473, cgraph_uid=1, symbol_order=0)

void frames (struct F * f, float tincr)
{
  int j;
  short int * s;
  int i;
  float t;
  int _1;
  float _2;
  int _3;
  int _4;
  long unsigned int _5;
  long unsigned int _6;
  short int * _7;
  short int _8;
  sizetype _9;
  sizetype _10;
  short int * _11;
  int _12;
  int _38;

  <bb 2> [local count: 1193046]:

  <bb 3> [local count: 118111600]:
  # t_41 = PHI <t_40(7), 0.0(2)>
  # i_42 = PHI <i_26(7), 0(2)>
  _1 = writable (f_21(D));
  if (_1 < 0)
    goto <bb 4>; [25.50%]
  else
    goto <bb 5>; [74.50%]

  <bb 4> [local count: 30118458]:
  die ();

  <bb 5> [local count: 118111600]:
  s_24 = f_21(D)->data;
  _38 = f_21(D)->n;
  if (_38 > 0)
    goto <bb 6>; [89.00%]
  else
    goto <bb 7>; [11.00%]

  <bb 6> [local count: 955630224]:
  # t_39 = PHI <t_30(6), t_41(5)>
  # j_43 = PHI <j_31(6), 0(5)>
  _2 = t_39 * 1.0e+4;
  _3 = (int) _2;
  _4 = j_43 * 2;
  _5 = (long unsigned int) _4;
  _6 = _5 * 2;
  _7 = s_24 + _6;
  _8 = (short int) _3;
  *_7 = _8;
  _9 = _5 + 1;
  _10 = _9 * 2;
  _11 = s_24 + _10;
  *_11 = _8;
  t_30 = t_39 + tincr_29(D);
  j_31 = j_43 + 1;
  _12 = f_21(D)->n;
  if (_12 > j_31)
    goto <bb 6>; [89.00%]
  else
    goto <bb 7>; [11.00%]

  <bb 7> [local count: 118111600]:
  # t_40 = PHI <t_30(6), t_41(5)>
  encode (f_21(D));
  i_26 = i_42 + 1;
  if (i_26 <= 199)
    goto <bb 3>; [98.99%]
  else
    goto <bb 8>; [1.01%]

  <bb 8> [local count: 1193046]:
  return;

}


