
;; Function or_two_eq (or_two_eq, funcdef_no=0, decl_uid=3609, cgraph_uid=1, symbol_order=0)

int or_two_eq (int e)
{
  int _1;
  _Bool _6;
  _Bool _7;
  _Bool _8;

  <bb 2> [local count: 1073741824]:
  _6 = e_3(D) == -541478725;
  _7 = e_3(D) == -35;
  _8 = _6 | _7;
  if (_8 != 0)
    goto <bb 4>; [48.64%]
  else
    goto <bb 3>; [51.36%]

  <bb 3> [local count: 551490944]:
  hit (e_3(D));

  <bb 4> [local count: 1073741824]:
  # _1 = PHI <e_3(D)(3), 0(2)>
  return _1;

}



;; Function and_range (and_range, funcdef_no=1, decl_uid=3612, cgraph_uid=2, symbol_order=1)

int and_range (int x)
{
  unsigned int _5;
  unsigned int _6;

  <bb 2> [local count: 1073741824]:
  _5 = (unsigned int) x_2(D);
  _6 = _5 + 4294967292;
  if (_6 <= 5)
    goto <bb 3>; [16.50%]
  else
    goto <bb 4>; [83.50%]

  <bb 3> [local count: 177167400]:
  hit (x_2(D));

  <bb 4> [local count: 1073741824]:
  return x_2(D);

}



;; Function and_fold (and_fold, funcdef_no=2, decl_uid=3615, cgraph_uid=3, symbol_order=2)

int and_fold (int x)
{
  <bb 2> [local count: 1073741824]:
  if (x_2(D) == 5)
    goto <bb 3>; [16.50%]
  else
    goto <bb 4>; [83.50%]

  <bb 3> [local count: 177167400]:
  hit (x_2(D));

  <bb 4> [local count: 1073741824]:
  return x_2(D);

}



;; Function and_empty (and_empty, funcdef_no=3, decl_uid=3618, cgraph_uid=4, symbol_order=3)

int and_empty (int x)
{
  <bb 2> [local count: 1073741824]:
  return x_1(D);

}



;; Function same_ops (same_ops, funcdef_no=4, decl_uid=3622, cgraph_uid=5, symbol_order=4)

int same_ops (int a, int b)
{
  <bb 2> [local count: 1073741824]:
  if (a_2(D) < b_3(D))
    goto <bb 3>; [33.00%]
  else
    goto <bb 4>; [67.00%]

  <bb 3> [local count: 354334800]:
  hit (a_2(D));
  goto <bb 6>; [100.00%]

  <bb 4> [local count: 719407025]:
  if (a_2(D) == b_3(D))
    goto <bb 5>; [20.24%]
  else
    goto <bb 6>; [79.76%]

  <bb 5> [local count: 145607981]:
  hit (a_2(D));

  <bb 6> [local count: 1073741824]:
  return a_2(D);

}



;; Function ne_le (ne_le, funcdef_no=5, decl_uid=3625, cgraph_uid=6, symbol_order=5)

int ne_le (int x)
{
  <bb 2> [local count: 1073741823]:
  if (x_2(D) <= 6)
    goto <bb 3>; [21.78%]
  else
    goto <bb 4>; [78.22%]

  <bb 3> [local count: 233860966]:
  hit (x_2(D));

  <bb 4> [local count: 1073741824]:
  return x_2(D);

}



;; Function with_stmt (with_stmt, funcdef_no=6, decl_uid=3629, cgraph_uid=7, symbol_order=6)

int with_stmt (int x, int y)
{
  int z;

  <bb 2> [local count: 1073741824]:
  if (x_2(D) > 0)
    goto <bb 3>; [59.00%]
  else
    goto <bb 5>; [41.00%]

  <bb 3> [local count: 633507681]:
  z_5 = y_4(D) * 3;
  if (z_5 > 4)
    goto <bb 4>; [33.00%]
  else
    goto <bb 5>; [67.00%]

  <bb 4> [local count: 209057533]:
  hit (z_5);

  <bb 5> [local count: 1073741824]:
  return x_2(D);

}



;; Function undef_phi (undef_phi, funcdef_no=7, decl_uid=3634, cgraph_uid=8, symbol_order=7)

int undef_phi (int x, int y)
{
  int d;
  _Bool _11;
  _Bool _12;
  _Bool _13;

  <bb 2> [local count: 1073741824]:
  if (y_4(D) != 0)
    goto <bb 3>; [33.00%]
  else
    goto <bb 4>; [67.00%]

  <bb 3> [local count: 354334800]:
  d_8 = get ();

  <bb 4> [local count: 1073741824]:
  # d_1 = PHI <d_5(D)(2), d_8(3)>
  _11 = d_1 != 0;
  _12 = x_9(D) > 0;
  _13 = _11 & _12;
  if (_13 != 0)
    goto <bb 5>; [19.47%]
  else
    goto <bb 6>; [80.53%]

  <bb 5> [local count: 209057533]:
  hit (x_9(D));

  <bb 6> [local count: 1073741824]:
  return x_9(D);

}



;; Function or_fold (or_fold, funcdef_no=8, decl_uid=3638, cgraph_uid=9, symbol_order=8)

int or_fold (int x)
{
  int _1;

  <bb 2> [local count: 1073741823]:
  if (x_3(D) <= 5)
    goto <bb 4>; [57.11%]
  else
    goto <bb 3>; [42.89%]

  <bb 3> [local count: 460564370]:
  hit (x_3(D));

  <bb 4> [local count: 1073741824]:
  # _1 = PHI <x_3(D)(3), 0(2)>
  return _1;

}


