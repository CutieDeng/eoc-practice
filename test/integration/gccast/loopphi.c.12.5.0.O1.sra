
;; Function f (f, funcdef_no=0, decl_uid=3608, cgraph_uid=1, symbol_order=0)

void f (int n)
{
  int i;
  int force.0_1;
  int _2;
  int _3;
  int _4;

  <bb 2> [local count: 118312577]:
  if (n_9(D) < 0)
    goto <bb 9>; [26.36%]
  else
    goto <bb 3>; [73.64%]

  <bb 3> [local count: 87125382]:
  force.0_1 = force;
  if (force.0_1 != 0)
    goto <bb 4>; [33.00%]
  else
    goto <bb 5>; [67.00%]

  <bb 4> [local count: 28751376]:
  g (5);

  <bb 5> [local count: 87125382]:
  # i_6 = PHI <0(4), 0(3)>
  if (i_6 <= 99)
    goto <bb 6>; [99.00%]
  else
    goto <bb 9>; [1.00%]

  <bb 6> [local count: 1063004409]:
  # i_18 = PHI <i_15(8), i_6(5)>
  _2 = g (i_18);
  if (_2 < 0)
    goto <bb 9>; [3.66%]
  else
    goto <bb 7>; [96.34%]

  <bb 7> [local count: 1024098447]:
  _3 = i_18 + 7;
  _4 = g (_3);
  if (_4 < 0)
    goto <bb 9>; [3.66%]
  else
    goto <bb 8>; [96.34%]

  <bb 8> [local count: 986616442]:
  i_15 = i_18 + 1;
  if (i_15 <= 99)
    goto <bb 6>; [99.00%]
  else
    goto <bb 9>; [1.00%]

  <bb 9> [local count: 118312578]:
  return;

}



;; Function k (k, funcdef_no=1, decl_uid=3617, cgraph_uid=2, symbol_order=1)

int k (char * * argv, int argc)
{
  int i;
  int _1;
  char * _2;
  char _3;
  int force.1_5;
  int _6;
  int _8;

  <bb 2> [local count: 312727306]:
  _1 = g (argc_14(D));
  _2 = MEM[(char * *)argv_17(D) + 8B];
  _3 = MEM[(char *)_2 + 1B];
  switch (_3) <default: <L3> [25.00%], case 97: <L0> [25.00%], case 98: <L1> [25.00%], case 99: <L2> [25.00%]>

  <bb 3> [local count: 78181827]:
<L0>:
  g (1);
  goto <bb 6>; [100.00%]

  <bb 4> [local count: 78181827]:
<L1>:
  g (2);
  goto <bb 6>; [100.00%]

  <bb 5> [local count: 78181827]:
<L2>:
  g (3);

  <bb 6> [local count: 312727306]:
<L3>:
  if (_1 == 0)
    goto <bb 7>; [33.00%]
  else
    goto <bb 8>; [67.00%]

  <bb 7> [local count: 103200010]:
  g (4);

  <bb 8> [local count: 312727306]:
  force.1_5 = force;
  if (force.1_5 != 0)
    goto <bb 9>; [33.00%]
  else
    goto <bb 10>; [67.00%]

  <bb 9> [local count: 103200010]:
  g (6);

  <bb 10> [local count: 312727306]:
  # i_16 = PHI <0(9), 0(8)>
  if (i_16 <= 2)
    goto <bb 11>; [75.00%]
  else
    goto <bb 13>; [25.00%]

  <bb 11> [local count: 805306369]:
  # i_27 = PHI <i_24(12), i_16(10)>
  _6 = g (i_27);
  if (_6 < 0)
    goto <bb 13>; [5.50%]
  else
    goto <bb 12>; [94.50%]

  <bb 12> [local count: 761014520]:
  i_24 = i_27 + 1;
  if (i_24 <= 2)
    goto <bb 11>; [75.00%]
  else
    goto <bb 13>; [25.00%]

  <bb 13> [local count: 312727306]:
  # _8 = PHI <1(11), 0(12), 0(10)>
  return _8;

}


