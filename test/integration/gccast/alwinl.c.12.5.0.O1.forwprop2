
;; Function setup (setup, funcdef_no=2, decl_uid=3627, cgraph_uid=3, symbol_order=2)

int setup (struct src * s, int flag)
{
  int a$den;
  int a$num;
  struct ctx * c;
  int _10;
  int _11;

  <bb 2> [local count: 1073741824]:
  c_5 = mk ();
  if (flag_6(D) != 0)
    goto <bb 3>; [50.00%]
  else
    goto <bb 4>; [50.00%]

  <bb 3> [local count: 536870913]:
  a$num_12 = s_8(D)->fr.num;
  a$den_1 = s_8(D)->fr.den;
  MEM <int> [(struct ctx *)c_5 + 4B] = a$den_1;
  MEM <int> [(struct ctx *)c_5 + 8B] = a$num_12;
  goto <bb 5>; [100.00%]

  <bb 4> [local count: 536870913]:
  _11 = flag_6(D) + 1;
  c_5->tb.num = _11;

  <bb 5> [local count: 1073741824]:
  use (c_5);
  _10 = c_5->y;
  return _10;

}



;; Function only_always (only_always, funcdef_no=3, decl_uid=3631, cgraph_uid=4, symbol_order=3)

int only_always (struct src * s)
{
  int a$den;
  int a$num;
  struct ctx * c;
  int _7;

  <bb 2> [local count: 1073741824]:
  c_3 = mk ();
  a$num_5 = s_4(D)->fr.num;
  a$den_8 = s_4(D)->fr.den;
  MEM <int> [(struct ctx *)c_3 + 4B] = a$den_8;
  MEM <int> [(struct ctx *)c_3 + 8B] = a$num_5;
  use (c_3);
  _7 = c_3->x;
  return _7;

}


