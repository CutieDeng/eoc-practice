
;; Function die (die, funcdef_no=0, decl_uid=4465, cgraph_uid=2, symbol_order=1) (executed once)

void die (int c)
{
  <bb 2> [local count: 1073741824]:
  gv = c_2(D);
  stop (c_2(D));

}



;; Function level (level, funcdef_no=1, decl_uid=4468, cgraph_uid=3, symbol_order=2)

int level ()
{
  int _2;

  <bb 2> [local count: 1073741824]:
  _2 = gv;
  return _2;

}



;; Function check (check, funcdef_no=2, decl_uid=4471, cgraph_uid=4, symbol_order=3)

int check (int n)
{
  int _4;

  <bb 2> [local count: 1073741824]:
  if (n_1(D) < 0)
    goto <bb 3>; [0.04%]
  else
    goto <bb 4>; [99.96%]

  <bb 3> [local count: 429496]:
  die (n_1(D));

  <bb 4> [local count: 1073312328]:
  _4 = n_1(D) * 2;
  return _4;

}



;; Function use (use, funcdef_no=3, decl_uid=4475, cgraph_uid=5, symbol_order=4)

int use (int n, int m)
{
  int _1;
  int _2;
  int _6;

  <bb 2> [local count: 1073741824]:
  _1 = check (n_4(D));
  _2 = check (m_5(D));
  _6 = _1 + _2;
  return _6;

}


