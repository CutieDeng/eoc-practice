
;; Function o1 (o1, funcdef_no=0, decl_uid=4468, cgraph_uid=1, symbol_order=0)

void o1 (unsigned int a)
{
  unsigned int b;
  int b.0_1;

  <bb 2> [local count: 1073741824]:
  b_4 = a_3(D) + 1;
  b.0_1 = (int) b_4;
  h (b.0_1);
  if (a_3(D) > b_4)
    goto <bb 3>; [33.00%]
  else
    goto <bb 5>; [67.00%]

  <bb 3> [local count: 354334800]:
  h (1);
  if (a_3(D) != 4294967295)
    goto <bb 4>; [48.88%]
  else
    goto <bb 5>; [51.12%]

  <bb 4> [local count: 173198849]:
  g1 ();

  <bb 5> [local count: 1073741824]:
  return;

}



;; Function o2 (o2, funcdef_no=1, decl_uid=4472, cgraph_uid=2, symbol_order=1)

void o2 (unsigned int a)
{
  unsigned int b;
  int b.1_1;

  <bb 2> [local count: 1073741824]:
  b_4 = a_3(D) + 3;
  b.1_1 = (int) b_4;
  h (b.1_1);
  if (a_3(D) > b_4)
    goto <bb 3>; [33.00%]
  else
    goto <bb 5>; [67.00%]

  <bb 3> [local count: 354334800]:
  h (1);
  if (a_3(D) <= 4294967279)
    goto <bb 4>; [33.00%]
  else
    goto <bb 5>; [67.00%]

  <bb 4> [local count: 116930483]:
  g1 ();

  <bb 5> [local count: 1073741824]:
  return;

}



;; Function o3 (o3, funcdef_no=2, decl_uid=4476, cgraph_uid=3, symbol_order=2)

void o3 (unsigned int a)
{
  unsigned int b;
  int b.2_1;

  <bb 2> [local count: 1073741824]:
  b_4 = a_3(D) + 4294967295;
  b.2_1 = (int) b_4;
  h (b.2_1);
  if (a_3(D) < b_4)
    goto <bb 3>; [33.00%]
  else
    goto <bb 5>; [67.00%]

  <bb 3> [local count: 354334800]:
  h (1);
  if (a_3(D) != 0)
    goto <bb 4>; [33.00%]
  else
    goto <bb 5>; [67.00%]

  <bb 4> [local count: 116930483]:
  g1 ();

  <bb 5> [local count: 1073741824]:
  return;

}



;; Function o4 (o4, funcdef_no=3, decl_uid=4480, cgraph_uid=4, symbol_order=3)

void o4 (unsigned int a)
{
  unsigned int b;
  int b.3_1;

  <bb 2> [local count: 1073741824]:
  b_4 = a_3(D) + 1;
  b.3_1 = (int) b_4;
  h (b.3_1);
  if (a_3(D) < b_4)
    goto <bb 3>; [33.00%]
  else
    goto <bb 5>; [67.00%]

  <bb 3> [local count: 354334800]:
  h (1);
  if (a_3(D) == 4294967295)
    goto <bb 4>; [20.24%]
  else
    goto <bb 5>; [79.76%]

  <bb 4> [local count: 71717363]:
  g1 ();

  <bb 5> [local count: 1073741824]:
  return;

}



;; Function o5 (o5, funcdef_no=4, decl_uid=4484, cgraph_uid=5, symbol_order=4)

void o5 (int a)
{
  int b;

  <bb 2> [local count: 1073741824]:
  b_2 = a_1(D) + 1;
  h (b_2);
  return;

}



;; Function o6 (o6, funcdef_no=5, decl_uid=4488, cgraph_uid=6, symbol_order=5)

void o6 (unsigned int a)
{
  unsigned int b;
  int b.4_1;

  <bb 2> [local count: 1073741824]:
  b_4 = a_3(D) + 5;
  b.4_1 = (int) b_4;
  h (b.4_1);
  if (a_3(D) > b_4)
    goto <bb 3>; [33.00%]
  else
    goto <bb 5>; [67.00%]

  <bb 3> [local count: 354334800]:
  h (1);
  if (a_3(D) <= 4294967289)
    goto <bb 4>; [33.00%]
  else
    goto <bb 5>; [67.00%]

  <bb 4> [local count: 116930483]:
  g1 ();

  <bb 5> [local count: 1073741824]:
  return;

}



;; Function o7 (o7, funcdef_no=6, decl_uid=4492, cgraph_uid=7, symbol_order=6)

void o7 (unsigned int a)
{
  unsigned int b;
  int b.5_1;

  <bb 2> [local count: 1073741824]:
  b_4 = a_3(D) + 3;
  b.5_1 = (int) b_4;
  h (b.5_1);
  if (a_3(D) > b_4)
    goto <bb 3>; [33.00%]
  else
    goto <bb 5>; [67.00%]

  <bb 3> [local count: 354334800]:
  h (1);
  if (a_3(D) <= 4294967292)
    goto <bb 4>; [33.00%]
  else
    goto <bb 5>; [67.00%]

  <bb 4> [local count: 116930483]:
  g1 ();

  <bb 5> [local count: 1073741824]:
  return;

}


