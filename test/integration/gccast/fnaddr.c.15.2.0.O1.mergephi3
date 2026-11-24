
;; Function a_strong (a_strong, funcdef_no=0, decl_uid=4471, cgraph_uid=1, symbol_order=0)

int a_strong (int a)
{
  int _4;

  <bb 2> [local count: 1073741824]:
  _4 = strong_fn (a_2(D));
  return _4;

}



;; Function a_weak (a_weak, funcdef_no=1, decl_uid=4474, cgraph_uid=2, symbol_order=1)

int a_weak (int a)
{
  long unsigned int weak_fn.1_1;
  int _2;
  int _7;

  <bb 2> [local count: 1073741824]:
  weak_fn.1_1 = (long unsigned int) weak_fn;
  if (weak_fn.1_1 != 0)
    goto <bb 3>; [20.24%]
  else
    goto <bb 4>; [79.76%]

  <bb 3> [local count: 217325344]:
  _7 = weak_fn (a_5(D));

  <bb 4> [local count: 1073741824]:
  # _2 = PHI <_7(3), 1(2)>
  return _2;

}



;; Function a_svar (a_svar, funcdef_no=2, decl_uid=4477, cgraph_uid=3, symbol_order=2)

int a_svar ()
{
  int _2;

  <bb 2> [local count: 1073741824]:
  _2 = strong_var;
  return _2;

}



;; Function a_wvar (a_wvar, funcdef_no=3, decl_uid=4480, cgraph_uid=4, symbol_order=3)

int a_wvar ()
{
  int _1;
  int _3;

  <bb 2> [local count: 1073741824]:
  if (&weak_var == 0B)
    goto <bb 4>; [18.09%]
  else
    goto <bb 3>; [81.91%]

  <bb 3> [local count: 879501928]:
  _3 = weak_var;

  <bb 4> [local count: 1073741824]:
  # _1 = PHI <0(2), _3(3)>
  return _1;

}



;; Function a_local (a_local, funcdef_no=4, decl_uid=4483, cgraph_uid=5, symbol_order=4)

int a_local (int a)
{
  int loc;
  int _5;

  <bb 2> [local count: 1073741824]:
  loc = a_2(D);
  sink (&loc);
  _5 = loc;
  loc ={v} {CLOBBER(eos)};
  return _5;

}


