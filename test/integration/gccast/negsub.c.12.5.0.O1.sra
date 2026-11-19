
;; Function f_rest (f_rest, funcdef_no=3, decl_uid=4628, cgraph_uid=4, symbol_order=3)

long unsigned int f_rest (long unsigned int a, long unsigned int b)
{
  long unsigned int d;
  long unsigned int _6;
  long unsigned int _7;

  <bb 2> [local count: 1073741824]:
  d_3 = a_1(D) - b_2(D);
  use (d_3);
  _7 = b_2(D) - a_1(D);
  _6 = _7 + 4096;
  return _6;

}



;; Function main (main, funcdef_no=5, decl_uid=4642, cgraph_uid=6, symbol_order=5) (executed once)

int main (int argc, char * * argv)
{
  int i;
  const char * name;
  int _3;
  int _12;
  const char * _14;
  int _16;

  <bb 2> [local count: 1073741824]:
  if (argc_5(D) <= 1)
    goto <bb 3>; [25.50%]
  else
    goto <bb 4>; [74.50%]

  <bb 3> [local count: 273804168]:
  exit (0);

  <bb 4> [local count: 799937656]:
  if (argc_5(D) > 5)
    goto <bb 6>; [0.04%]
  else
    goto <bb 5>; [99.96%]

  <bb 5> [local count: 799617681]:
  goto <bb 7>; [100.00%]

  <bb 6> [local count: 319975]:
  exit (1);

  <bb 7> [local count: 2621697279]:
  # i_24 = PHI <i_15(9), 0(5)>
  _12 = next ();
  if (argc_5(D) == _12)
    goto <bb 8>; [5.50%]
  else
    goto <bb 9>; [94.50%]

  <bb 8> [local count: 144193350]:
  _14 = names[i_24];
  goto <bb 10>; [100.00%]

  <bb 9> [local count: 2477503932]:
  i_15 = i_24 + 1;
  if (i_15 <= 3)
    goto <bb 7>; [80.00%]
  else
    goto <bb 10>; [20.00%]

  <bb 10> [local count: 799617681]:
  # _16 = PHI <0(8), -1(9)>
  # name_22 = PHI <_14(8), name_23(D)(9)>
  if (_16 < 0)
    goto <bb 12>; [42.09%]
  else
    goto <bb 11>; [57.91%]

  <bb 11> [local count: 463058599]:
  uses (name_22);

  <bb 12> [local count: 799617681]:
  # _3 = PHI <1(10), 0(11)>
  return _3;

}


