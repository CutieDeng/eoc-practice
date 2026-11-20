
;; Function up (up, funcdef_no=1, decl_uid=4055, cgraph_uid=2, symbol_order=1)

void up (int n)
{
  int i;

  <bb 2> [local count: 118111600]:
  if (n_4(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 3> [local count: 955630225]:
  # i_9 = PHI <i_6(3), 0(2)>
  printf ("plane %d\n", i_9);
  i_6 = i_9 + 1;
  if (n_4(D) > i_6)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 4> [local count: 118111600]:
  return;

}



;; Function down (down, funcdef_no=2, decl_uid=4063, cgraph_uid=3, symbol_order=2)

void down (int n)
{
  int i;

  <bb 2> [local count: 118111600]:
  if (n_3(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 3> [local count: 955630225]:
  # i_9 = PHI <i_6(3), n_3(D)(2)>
  printf ("%d,", i_9);
  i_6 = i_9 + -1;
  if (i_6 > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 4> [local count: 118111600]:
  return;

}



;; Function counted (counted, funcdef_no=3, decl_uid=4071, cgraph_uid=4, symbol_order=3)

void counted ()
{
  int i;

  <bb 2> [local count: 10737416]:

  <bb 3> [local count: 1063004409]:
  # i_8 = PHI <i_5(3), 0(2)>
  printf ("%d;", i_8);
  i_5 = i_8 + 1;
  if (i_5 <= 99)
    goto <bb 3>; [99.00%]
  else
    goto <bb 4>; [1.00%]

  <bb 4> [local count: 10737416]:
  return;

}



;; Function conv (conv, funcdef_no=4, decl_uid=4080, cgraph_uid=5, symbol_order=4)

void conv (long int * a, int n)
{
  int i;
  long unsigned int _1;
  long unsigned int _2;
  long int * _3;
  long int _4;

  <bb 2> [local count: 118111600]:
  if (n_8(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 3> [local count: 955630225]:
  # i_16 = PHI <i_13(3), 0(2)>
  _1 = (long unsigned int) i_16;
  _2 = _1 * 8;
  _3 = a_9(D) + _2;
  _4 = get (i_16);
  *_3 = _4;
  printf ("%d:%ld\n", i_16, _4);
  i_13 = i_16 + 1;
  if (n_8(D) > i_13)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 4> [local count: 118111600]:
  return;

}


