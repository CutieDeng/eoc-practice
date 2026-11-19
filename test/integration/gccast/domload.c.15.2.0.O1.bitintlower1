
;; Function f_load (f_load, funcdef_no=1, decl_uid=4479, cgraph_uid=2, symbol_order=1)

int f_load (int k)
{
  int i;
  void * y;
  void * x;
  void * c;
  int _1;
  int _2;
  int _3;
  int _16;
  int _19;
  int _21;

  <bb 2> [local count: 1073741824]:
  c = 0B;
  use (&c);
  x_8 = c;
  counter = k_9(D);

  <bb 3> [local count: 4842673714]:
  # i_12 = PHI <i_20(4), 0(2)>
  _19 = tab[i_12];
  if (k_9(D) == _19)
    goto <bb 6>; [5.50%]
  else
    goto <bb 4>; [94.50%]

  <bb 4> [local count: 4576326663]:
  i_20 = i_12 + 1;
  if (i_20 <= 5)
    goto <bb 3>; [82.36%]
  else
    goto <bb 5>; [17.64%]

  <bb 5> [local count: 807394773]:
  report (k_9(D));

  <bb 6> [local count: 1073741829]:
  # _21 = PHI <i_12(3), -1(5)>
  if (_21 < 0)
    goto <bb 8>; [1.46%]
  else
    goto <bb 7>; [98.54%]

  <bb 7> [local count: 1058065192]:
  y_13 = c;
  _1 = sink (x_8, _21);
  _2 = sink (y_13, _21);
  _16 = _1 + _2;

  <bb 8> [local count: 1073741824]:
  # _3 = PHI <-1(6), _16(7)>
  c ={v} {CLOBBER(eos)};
  return _3;

}



;; Function f_load2 (f_load2, funcdef_no=3, decl_uid=4494, cgraph_uid=4, symbol_order=3)

int f_load2 (int k)
{
  int i;
  void * y;
  void * x;
  void * c;
  int _1;
  int _2;
  int _3;
  int _15;
  int _18;
  int _20;

  <bb 2> [local count: 1073741824]:
  c = 0B;
  use (&c);
  x_8 = c;

  <bb 3> [local count: 4842673714]:
  # i_11 = PHI <i_19(4), 0(2)>
  _18 = tab[i_11];
  if (k_9(D) == _18)
    goto <bb 6>; [5.50%]
  else
    goto <bb 4>; [94.50%]

  <bb 4> [local count: 4576326663]:
  i_19 = i_11 + 1;
  if (i_19 <= 5)
    goto <bb 3>; [82.36%]
  else
    goto <bb 5>; [17.64%]

  <bb 5> [local count: 807394773]:
  report (k_9(D));

  <bb 6> [local count: 1073741829]:
  # _20 = PHI <i_11(3), -1(5)>
  if (_20 < 0)
    goto <bb 8>; [1.46%]
  else
    goto <bb 7>; [98.54%]

  <bb 7> [local count: 1058065192]:
  y_12 = c;
  _1 = sink (x_8, _20);
  _2 = sink (y_12, _20);
  _15 = _1 + _2;

  <bb 8> [local count: 1073741824]:
  # _3 = PHI <-1(6), _15(7)>
  c ={v} {CLOBBER(eos)};
  return _3;

}


