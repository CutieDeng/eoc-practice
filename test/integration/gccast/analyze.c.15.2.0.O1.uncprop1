
;; Function cb (cb, funcdef_no=2, decl_uid=4476, cgraph_uid=3, symbol_order=2)

int cb (char * q)
{
  char _1;
  int _4;

  <bb 2> [local count: 1073741824]:
  _1 = *q_2(D);
  _4 = (int) _1;
  return _4;

}



;; Function caller (caller, funcdef_no=3, decl_uid=4479, cgraph_uid=4, symbol_order=3)

int caller (char * s)
{
  char c;
  int _6;
  int _8;
  char _9;
  int _10;
  int _11;

  <bb 2> [local count: 1073741824]:
  c_7 = *s_4(D);
  _8 = (int) c_7;
  _9 = MEM[(char *)s_4(D) + 1B];
  _10 = (int) _9;
  _11 = _8 + _10;
  _6 = _8 + _11;
  return _6;

}



;; Function getcb (getcb, funcdef_no=4, decl_uid=4484, cgraph_uid=5, symbol_order=4)

int (*<T67a>) (char *) getcb ()
{
  <bb 2> [local count: 1073741824]:
  return cb;

}



;; Function counter (counter, funcdef_no=5, decl_uid=4487, cgraph_uid=6, symbol_order=5)

int counter ()
{
  static int n = 3;
  int n.3_1;
  int _2;

  <bb 2> [local count: 1073741824]:
  n.3_1 = n;
  _2 = n.3_1 + 1;
  n = _2;
  return n.3_1;

}



;; Function name (name, funcdef_no=6, decl_uid=4491, cgraph_uid=7, symbol_order=6)

const char * name ()
{
  static const char __func__[5] = "name";

  <bb 2> [local count: 1073741824]:
  return &__func__;

}



;; Function apply (apply, funcdef_no=7, decl_uid=4497, cgraph_uid=8, symbol_order=7)

int apply (int (*<T680>) (int) fp, int x)
{
  int _5;

  <bb 2> [local count: 1073741824]:
  _5 = fp_2(D) (x_3(D));
  return _5;

}



;; Function args (args, funcdef_no=8, decl_uid=4501, cgraph_uid=9, symbol_order=8)

int args (int a, int b)
{
  int _1;
  int _2;
  int _9;

  <bb 2> [local count: 1073741824]:
  _1 = g (a_4(D));
  _2 = h (b_6(D));
  _9 = k (_1, _2);
  return _9;

}


