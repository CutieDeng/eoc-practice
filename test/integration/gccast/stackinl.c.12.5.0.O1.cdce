
;; Function big (big, funcdef_no=0, decl_uid=3608, cgraph_uid=1, symbol_order=0)

int big (int a)
{
  char b2[64];
  char buf[1024];
  char _1;
  int _2;
  char _3;
  int _4;
  int _9;

  <bb 2> [local count: 1073741824]:
  use (&buf, a_6(D));
  use (&b2, a_6(D));
  _1 = buf[0];
  _2 = (int) _1;
  _3 = b2[1];
  _4 = (int) _3;
  _9 = _2 + _4;
  buf ={v} {CLOBBER(eol)};
  b2 ={v} {CLOBBER(eol)};
  return _9;

}



;; Function caller (caller, funcdef_no=2, decl_uid=3617, cgraph_uid=3, symbol_order=2)

int caller (int x)
{
  char buf[16];
  int r;
  char own[8];
  char _1;
  int _2;
  int _9;
  int _11;
  char _13;
  int _14;

  <bb 2> [local count: 1073741824]:
  use (&own, x_4(D));
  use (&buf, x_4(D));
  _13 = buf[0];
  _14 = (int) _13;
  buf ={v} {CLOBBER(eol)};
  _9 = big (x_4(D));
  r_10 = _9 + _14;
  _1 = own[0];
  _2 = (int) _1;
  _11 = _2 + r_10;
  own ={v} {CLOBBER(eol)};
  return _11;

}



;; Function caller2 (caller2, funcdef_no=4, decl_uid=3626, cgraph_uid=5, symbol_order=4)

int caller2 (int x)
{
  char buf[300];
  char own[512];
  char _2;
  int _3;
  int _8;
  char _10;
  int _11;

  <bb 2> [local count: 1073741824]:
  use (&own, x_5(D));
  use (&buf, x_5(D));
  _10 = buf[0];
  _11 = (int) _10;
  buf ={v} {CLOBBER(eol)};
  _2 = own[1];
  _3 = (int) _2;
  _8 = _3 + _11;
  own ={v} {CLOBBER(eol)};
  return _8;

}



;; Function caller3 (caller3, funcdef_no=6, decl_uid=3634, cgraph_uid=7, symbol_order=6)

int caller3 (int x)
{
  char buf[200];
  int _5;
  char _6;
  int _7;

  <bb 2> [local count: 1073741824]:
  use (&buf, x_3(D));
  _6 = buf[2];
  _7 = (int) _6;
  buf ={v} {CLOBBER(eol)};
  _5 = _7 + 1;
  return _5;

}


