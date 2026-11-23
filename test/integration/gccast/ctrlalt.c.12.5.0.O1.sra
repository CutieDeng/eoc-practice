
;; Function big_f (big_f, funcdef_no=6, decl_uid=4648, cgraph_uid=7, symbol_order=6)

int big_f (int a)
{
  char b2[64];
  char buf[1024];
  char _1;
  int _2;
  char _3;
  int _4;
  int _9;

  <bb 2> [local count: 1073741824]:
  use_f (&buf, a_6(D));
  use_f (&b2, a_6(D));
  _1 = buf[0];
  _2 = (int) _1;
  _3 = b2[1];
  _4 = (int) _3;
  _9 = _2 + _4;
  buf ={v} {CLOBBER(eol)};
  b2 ={v} {CLOBBER(eol)};
  return _9;

}



;; Function drive (drive, funcdef_no=4, decl_uid=4634, cgraph_uid=5, symbol_order=4)

int drive (int n)
{
  int s;
  int i;
  int r;
  int _14;
  int _18;

  <bb 2> [local count: 118111600]:

  <bb 3> [local count: 1073741818]:
  # r_2 = PHI <0(2), r_10(7)>
  put (r_2);
  if (n_7(D) > 0)
    goto <bb 4>; [89.00%]
  else
    goto <bb 5>; [11.00%]

  <bb 4> [local count: 8687547500]:
  # i_25 = PHI <i_17(4), 0(3)>
  # s_26 = PHI <s_16(4), 0(3)>
  _14 = get (i_25);
  s_16 = _14 + s_26;
  i_17 = i_25 + 1;
  if (n_7(D) > i_17)
    goto <bb 4>; [89.00%]
  else
    goto <bb 5>; [11.00%]

  <bb 5> [local count: 1073741818]:
  # s_1 = PHI <s_16(4), 0(3)>
  _18 = get (n_7(D));
  if (_18 < 0)
    goto <bb 6>; [0.00%]
  else
    goto <bb 7>; [100.00%]

  <bb 6> [count: 0]:
  abort ();

  <bb 7> [local count: 1073741818]:
  r_10 = r_2 + s_1;
  if (_18 != 0)
    goto <bb 8>; [11.00%]
  else
    goto <bb 3>; [89.00%]

  <bb 8> [local count: 118111600]:
  return r_10;

}



;; Function plain_abort (plain_abort, funcdef_no=5, decl_uid=4642, cgraph_uid=6, symbol_order=5)

int plain_abort (int x)
{
  int _4;

  <bb 2> [local count: 1073741824]:
  if (x_1(D) == 3)
    goto <bb 3>; [0.00%]
  else
    goto <bb 4>; [100.00%]

  <bb 3> [count: 0]:
  abort ();

  <bb 4> [local count: 1073741824]:
  put (x_1(D));
  _4 = x_1(D) + 1;
  return _4;

}



;; Function no_inlined (no_inlined, funcdef_no=8, decl_uid=4657, cgraph_uid=9, symbol_order=8)

int no_inlined (int x)
{
  char own[8];
  char _1;
  int _2;
  int _7;
  int _8;

  <bb 2> [local count: 1073741824]:
  use_f (&own, x_4(D));
  _7 = big_f (x_4(D));
  _1 = own[0];
  _2 = (int) _1;
  _8 = _2 + _7;
  own ={v} {CLOBBER(eol)};
  return _8;

}



;; Function with_inlined (with_inlined, funcdef_no=9, decl_uid=4662, cgraph_uid=10, symbol_order=9)

int with_inlined (int x)
{
  char buf[16];
  int r;
  char own[8];
  char _1;
  int _2;
  int _11;
  char _13;
  int _14;

  <bb 2> [local count: 1073741824]:
  use_f (&own, x_4(D));
  r_7 = big_f (x_4(D));
  use_f (&buf, x_4(D));
  _13 = buf[0];
  _14 = (int) _13;
  buf ={v} {CLOBBER(eol)};
  r_10 = r_7 + _14;
  _1 = own[0];
  _2 = (int) _1;
  _11 = _2 + r_10;
  own ={v} {CLOBBER(eol)};
  return _11;

}



;; Function only_big (only_big, funcdef_no=10, decl_uid=4667, cgraph_uid=11, symbol_order=10)

int only_big (int x)
{
  int r;

  <bb 2> [local count: 1073741824]:
  r_4 = big_f (x_2(D));
  return r_4;

}


