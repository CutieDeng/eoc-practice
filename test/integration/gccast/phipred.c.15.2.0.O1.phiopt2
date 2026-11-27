
;; Function lo (lo, funcdef_no=0, decl_uid=4466, cgraph_uid=1, symbol_order=0)

int lo (int x)
{
  int r;
  int _5;

  <bb 2> [local count: 1073741824]:
  r_4 = step (x_2(D));
  _5 = MIN_EXPR <r_4, 0>;
  return _5;

}



;; Function hi (hi, funcdef_no=1, decl_uid=4470, cgraph_uid=2, symbol_order=1)

int hi (int x)
{
  int r;
  int _5;

  <bb 2> [local count: 1073741824]:
  r_4 = step (x_2(D));
  _5 = MAX_EXPR <r_4, 9>;
  return _5;

}



;; Function sel (sel, funcdef_no=2, decl_uid=4474, cgraph_uid=3, symbol_order=2)

int sel (int x)
{
  int r;
  int _1;
  int _8;

  <bb 2> [local count: 1073741824]:
  r_6 = step (x_4(D));
  if (r_6 < 0)
    goto <bb 3>; [14.99%]
  else
    goto <bb 4>; [85.01%]

  <bb 3> [local count: 160953896]:
  _8 = other ();

  <bb 4> [local count: 1073741824]:
  # _1 = PHI <_8(3), 0(2)>
  return _1;

}


