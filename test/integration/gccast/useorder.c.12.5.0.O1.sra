
;; Function main (main, funcdef_no=1, decl_uid=3619, cgraph_uid=2, symbol_order=1) (executed once)

int main (int argc, char * * argv)
{
  int i;
  const char * b;
  const char * a;
  const char * name;
  char * _1;
  int _4;
  int _17;
  const char * _19;
  int _21;

  <bb 2> [local count: 1073741824]:
  if (argc_6(D) <= 2)
    goto <bb 3>; [34.00%]
  else
    goto <bb 4>; [66.00%]

  <bb 3> [local count: 365072223]:
  _1 = *argv_8(D);
  use (_1);
  goto <bb 10>; [100.00%]

  <bb 4> [local count: 708669599]:
  a_9 = MEM[(char * *)argv_8(D) + 8B];
  b_10 = MEM[(char * *)argv_8(D) + 16B];

  <bb 5> [local count: 2323506848]:
  # i_29 = PHI <i_20(7), 0(4)>
  _17 = next ();
  if (_17 == i_29)
    goto <bb 6>; [5.50%]
  else
    goto <bb 7>; [94.50%]

  <bb 6> [local count: 127792876]:
  _19 = names[i_29];
  goto <bb 8>; [100.00%]

  <bb 7> [local count: 2195713972]:
  i_20 = i_29 + 1;
  if (i_20 <= 3)
    goto <bb 5>; [80.00%]
  else
    goto <bb 8>; [20.00%]

  <bb 8> [local count: 708669599]:
  # _21 = PHI <0(6), -1(7)>
  # name_27 = PHI <_19(6), name_28(D)(7)>
  if (_21 < 0)
    goto <bb 10>; [28.13%]
  else
    goto <bb 9>; [71.87%]

  <bb 9> [local count: 509320841]:
  use (a_9);
  use (b_10);
  use (name_27);

  <bb 10> [local count: 1073741821]:
  # _4 = PHI <1(3), 2(8), 0(9)>
  return _4;

}


