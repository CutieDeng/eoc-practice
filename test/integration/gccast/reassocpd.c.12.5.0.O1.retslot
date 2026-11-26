
;; Function noexit (noexit, funcdef_no=0, decl_uid=3613, cgraph_uid=1, symbol_order=0) (executed once)

void noexit (struct set * p)
{
  int x;
  long unsigned int _1;
  long unsigned int _2;
  int _3;
  unsigned int _4;
  unsigned int _5;
  int _6;
  int _7;
  int _15;

  <bb 5> [local count: 118111600]:

  <bb 2> [local count: 1073741824]:
  x_11 = get ();
  if (x_11 < 0)
    goto <bb 3>; [11.00%]
  else
    goto <bb 4>; [89.00%]

  <bb 3> [local count: 118111600]:
  stop ();

  <bb 4> [local count: 955630225]:
  _1 = (long unsigned int) x_11;
  _2 = _1 >> 5;
  _3 = p_12(D)->bits[_2];
  _15 = x_11 & 31;
  _4 = (unsigned int) _15;
  _5 = 1 << _4;
  _6 = (int) _5;
  _7 = _3 | _6;
  p_12(D)->bits[_2] = _7;
  goto <bb 2>; [100.00%]

}



;; Function spin (spin, funcdef_no=1, decl_uid=3620, cgraph_uid=2, symbol_order=1) (executed once)

void spin (struct set * p)
{
  int x;
  long unsigned int _1;
  long unsigned int _2;
  int _3;
  unsigned int _4;
  unsigned int _5;
  int _6;
  int _7;
  int _14;

  <bb 3> [local count: 10631108]:

  <bb 2> [local count: 1073741824]:
  x_11 = get ();
  _1 = (long unsigned int) x_11;
  _2 = _1 >> 5;
  _3 = p_12(D)->bits[_2];
  _14 = x_11 & 31;
  _4 = (unsigned int) _14;
  _5 = 1 << _4;
  _6 = (int) _5;
  _7 = _3 & _6;
  put (_7);

  <bb 4> [local count: 1073741824]:
  goto <bb 2>; [100.00%]

}


