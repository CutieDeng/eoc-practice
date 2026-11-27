
;; Function run (run, funcdef_no=1, decl_uid=3616, cgraph_uid=2, symbol_order=1) (executed once)

int run (int n)
{
  int r;
  int r;
  int _1;
  _Bool _2;
  int _3;
  int _15;
  int _17;
  int _19;
  int _21;

  <bb 2> [local count: 158539061]:
  r_14 = step (n_7(D));
  if (r_14 < 0)
    goto <bb 3>; [26.36%]
  else
    goto <bb 4>; [73.64%]

  <bb 3> [local count: 41790896]:
  report ("first", r_14);
  goto <bb 10>; [100.00%]

  <bb 4> [local count: 116748165]:
  _15 = n_7(D) + r_14;
  r_16 = step (_15);
  if (r_16 < 0)
    goto <bb 5>; [26.36%]
  else
    goto <bb 6>; [73.64%]

  <bb 5> [local count: 30774816]:
  report ("second", r_16);
  goto <bb 10>; [100.00%]

  <bb 6> [local count: 85973348]:
  _17 = r_16 * 3;
  r_18 = step (_17);
  if (r_18 < 0)
    goto <bb 7>; [26.36%]
  else
    goto <bb 8>; [73.64%]

  <bb 7> [local count: 22662575]:
  report ("third", r_18);
  goto <bb 10>; [100.00%]

  <bb 8> [local count: 63310774]:
  _19 = r_18 - n_7(D);
  r_20 = step (_19);
  if (r_20 < 0)
    goto <bb 9>; [14.99%]
  else
    goto <bb 10>; [85.01%]

  <bb 9> [local count: 9490285]:
  report ("fourth", r_20);

  <bb 10> [local count: 158539061]:
  # _21 = PHI <r_14(3), r_16(5), r_18(7), r_20(8), r_20(9)>
  if (_21 < 0)
    goto <bb 12>; [25.50%]
  else
    goto <bb 11>; [74.50%]

  <bb 11> [local count: 118111600]:
  # r_31 = PHI <_21(10)>
  if (r_31 > 0)
    goto <bb 13>; [89.00%]
  else
    goto <bb 14>; [11.00%]

  <bb 12> [local count: 40427461]:
  exit (1);

  <bb 13> [local count: 955630225]:
  # r_8 = PHI <r_12(13), r_31(11)>
  _1 = r_8 + -1;
  r_12 = step (_1);
  if (r_12 > 0)
    goto <bb 13>; [89.00%]
  else
    goto <bb 14>; [11.00%]

  <bb 14> [local count: 118111600]:
  # r_32 = PHI <r_12(13), r_31(11)>
  _2 = r_32 != 0;
  _3 = (int) _2;
  exit (_3);

}


