
;; Function t2 (t2, funcdef_no=0, decl_uid=3613, cgraph_uid=1, symbol_order=0)

void t2 (int a, int b, int k)
{
  <bb 2> [local count: 1073741823]:
  if (a_3(D) < b_4(D))
    goto <bb 3>; [33.00%]
  else
    goto <bb 6>; [67.00%]

  <bb 3> [local count: 354334800]:
  h (0);
  if (k_7(D) != 0)
    goto <bb 4>; [33.00%]
  else
    goto <bb 5>; [67.00%]

  <bb 4> [local count: 116930483]:
  h (1);

  <bb 5> [local count: 354334800]:
  h (k_7(D));

  <bb 6> [local count: 1073741824]:
  return;

}



;; Function t3 (t3, funcdef_no=1, decl_uid=3618, cgraph_uid=2, symbol_order=1)

void t3 (int a, int b, int k)
{
  <bb 2> [local count: 1073741824]:
  if (a_3(D) == b_4(D))
    goto <bb 3>; [34.00%]
  else
    goto <bb 7>; [66.00%]

  <bb 3> [local count: 365072224]:
  if (k_6(D) != 0)
    goto <bb 4>; [50.00%]
  else
    goto <bb 5>; [50.00%]

  <bb 4> [local count: 182536112]:
  h (1);
  goto <bb 6>; [100.00%]

  <bb 5> [local count: 182536112]:
  h (2);

  <bb 6> [local count: 365072224]:
  h (3);

  <bb 7> [local count: 1073741824]:
  return;

}



;; Function t4 (t4, funcdef_no=2, decl_uid=3623, cgraph_uid=3, symbol_order=2)

void t4 (int a, int b, int k)
{
  int iftmp.0_1;
  _Bool _10;
  _Bool _11;
  _Bool _12;

  <bb 2> [local count: 1073741824]:
  if (k_3(D) != 0)
    goto <bb 4>; [50.00%]
  else
    goto <bb 3>; [50.00%]

  <bb 3> [local count: 536870913]:

  <bb 4> [local count: 1073741824]:
  # iftmp.0_1 = PHI <a_5(D)(2), b_4(D)(3)>
  h (0);
  _10 = iftmp.0_1 <= b_4(D);
  _11 = b_4(D) > a_5(D);
  _12 = _10 & _11;
  if (_12 != 0)
    goto <bb 5>; [16.50%]
  else
    goto <bb 6>; [83.50%]

  <bb 5> [local count: 177167400]:
  g1 ();

  <bb 6> [local count: 1073741824]:
  h (iftmp.0_1);
  return;

}



;; Function t5 (t5, funcdef_no=3, decl_uid=3628, cgraph_uid=4, symbol_order=3)

void t5 (unsigned int a, int k)
{
  unsigned int b;
  int b.1_1;
  _Bool _2;
  _Bool _3;
  _Bool _4;

  <bb 2> [local count: 1073741824]:
  b_8 = a_7(D) + 1;
  b.1_1 = (int) b_8;
  h (b.1_1);
  if (k_11(D) != 0)
    goto <bb 3>; [33.00%]
  else
    goto <bb 4>; [67.00%]

  <bb 3> [local count: 354334800]:
  h (1);

  <bb 4> [local count: 1073741824]:
  _2 = a_7(D) <= 49;
  _3 = a_7(D) >= b_8;
  _4 = _2 & _3;
  if (_4 != 0)
    goto <bb 5>; [33.00%]
  else
    goto <bb 6>; [67.00%]

  <bb 5> [local count: 354334800]:
  g1 ();

  <bb 6> [local count: 1073741824]:
  return;

}



;; Function t6 (t6, funcdef_no=4, decl_uid=3634, cgraph_uid=5, symbol_order=4)

void t6 (int a, int b, int k)
{
  int d;

  <bb 2> [local count: 1073741823]:
  if (a_3(D) < b_4(D))
    goto <bb 3>; [33.00%]
  else
    goto <bb 8>; [67.00%]

  <bb 3> [local count: 354334800]:
  d_6 = b_4(D) - a_3(D);
  h (d_6);
  if (k_8(D) != 0)
    goto <bb 4>; [33.00%]
  else
    goto <bb 5>; [67.00%]

  <bb 4> [local count: 116930483]:
  h (1);

  <bb 5> [local count: 354334800]:
  if (d_6 > 0)
    goto <bb 6>; [59.00%]
  else
    goto <bb 7>; [41.00%]

  <bb 6> [local count: 209057533]:
  g1 ();
  goto <bb 8>; [100.00%]

  <bb 7> [local count: 145277267]:
  g2 ();

  <bb 8> [local count: 1073741824]:
  return;

}



;; Function t7 (t7, funcdef_no=5, decl_uid=3641, cgraph_uid=6, symbol_order=5)

void t7 (int a, int b, int c, int k)
{
  <bb 2> [local count: 1073741824]:
  if (a_3(D) == c_4(D))
    goto <bb 3>; [20.24%]
  else
    goto <bb 8>; [79.76%]

  <bb 3> [local count: 217325344]:
  h (0);
  if (c_4(D) == b_7(D))
    goto <bb 4>; [34.00%]
  else
    goto <bb 8>; [66.00%]

  <bb 4> [local count: 73890618]:
  if (k_8(D) != 0)
    goto <bb 5>; [33.00%]
  else
    goto <bb 6>; [67.00%]

  <bb 5> [local count: 24383904]:
  h (1);

  <bb 6> [local count: 73890618]:
  if (a_3(D) != b_7(D))
    goto <bb 7>; [48.88%]
  else
    goto <bb 8>; [51.12%]

  <bb 7> [local count: 36117734]:
  g1 ();

  <bb 8> [local count: 1073741824]:
  return;

}



;; Function u2 (u2, funcdef_no=6, decl_uid=3645, cgraph_uid=7, symbol_order=6)

void u2 (int a, int b)
{
  int x;

  <bb 2> [local count: 1073741823]:
  if (b_5(D) <= 9)
    goto <bb 3>; [33.00%]
  else
    goto <bb 8>; [67.00%]

  <bb 3> [local count: 354334800]:
  h (0);
  if (b_5(D) > a_8(D))
    goto <bb 4>; [33.00%]
  else
    goto <bb 5>; [67.00%]

  <bb 4> [local count: 116930483]:
  h (1);

  <bb 5> [local count: 354334800]:
  # x_1 = PHI <0(3), 1(4)>
  if (a_8(D) <= 19)
    goto <bb 6>; [33.00%]
  else
    goto <bb 7>; [67.00%]

  <bb 6> [local count: 116930483]:
  g1 ();

  <bb 7> [local count: 354334800]:
  h (x_1);

  <bb 8> [local count: 1073741824]:
  return;

}



;; Function t1 (t1, funcdef_no=7, decl_uid=3651, cgraph_uid=8, symbol_order=7)

void t1 (int a, int b, int c)
{
  int x;

  <bb 2> [local count: 1073741823]:
  if (b_5(D) < c_6(D))
    goto <bb 3>; [33.00%]
  else
    goto <bb 8>; [67.00%]

  <bb 3> [local count: 354334800]:
  h (0);
  if (b_5(D) > a_9(D))
    goto <bb 4>; [33.00%]
  else
    goto <bb 5>; [67.00%]

  <bb 4> [local count: 116930483]:
  h (1);

  <bb 5> [local count: 354334800]:
  # x_1 = PHI <0(3), 1(4)>
  if (c_6(D) > a_9(D))
    goto <bb 6>; [33.00%]
  else
    goto <bb 7>; [67.00%]

  <bb 6> [local count: 116930483]:
  g1 ();

  <bb 7> [local count: 354334800]:
  h (x_1);

  <bb 8> [local count: 1073741824]:
  return;

}



;; Function u1 (u1, funcdef_no=8, decl_uid=3657, cgraph_uid=9, symbol_order=8)

void u1 (int a, int b, int c)
{
  int x;

  <bb 2> [local count: 1073741823]:
  if (b_5(D) < c_6(D))
    goto <bb 3>; [33.00%]
  else
    goto <bb 8>; [67.00%]

  <bb 3> [local count: 354334800]:
  h (0);
  if (b_5(D) > a_9(D))
    goto <bb 4>; [33.00%]
  else
    goto <bb 5>; [67.00%]

  <bb 4> [local count: 116930483]:
  h (1);

  <bb 5> [local count: 354334800]:
  # x_1 = PHI <0(3), 1(4)>
  if (c_6(D) <= a_9(D))
    goto <bb 6>; [33.00%]
  else
    goto <bb 7>; [67.00%]

  <bb 6> [local count: 116930483]:
  g1 ();

  <bb 7> [local count: 354334800]:
  h (x_1);

  <bb 8> [local count: 1073741824]:
  return;

}



;; Function u3 (u3, funcdef_no=9, decl_uid=3663, cgraph_uid=10, symbol_order=9)

void u3 (int a, int b, int c)
{
  int x;

  <bb 2> [local count: 1073741824]:
  if (b_5(D) == c_6(D))
    goto <bb 3>; [20.24%]
  else
    goto <bb 8>; [79.76%]

  <bb 3> [local count: 217325344]:
  h (0);
  if (b_5(D) == a_9(D))
    goto <bb 4>; [20.24%]
  else
    goto <bb 5>; [79.76%]

  <bb 4> [local count: 43986649]:
  h (1);

  <bb 5> [local count: 217325344]:
  # x_1 = PHI <0(3), 1(4)>
  if (c_6(D) != a_9(D))
    goto <bb 6>; [48.88%]
  else
    goto <bb 7>; [51.12%]

  <bb 6> [local count: 106228627]:
  g1 ();

  <bb 7> [local count: 217325344]:
  h (x_1);

  <bb 8> [local count: 1073741824]:
  return;

}



;; Function u4 (u4, funcdef_no=10, decl_uid=3669, cgraph_uid=11, symbol_order=10)

void u4 (unsigned int a, unsigned int b, unsigned int c)
{
  unsigned int x;
  int x.2_1;

  <bb 2> [local count: 1073741823]:
  if (b_6(D) < c_7(D))
    goto <bb 3>; [33.00%]
  else
    goto <bb 8>; [67.00%]

  <bb 3> [local count: 354334800]:
  h (0);
  if (b_6(D) > a_10(D))
    goto <bb 4>; [33.00%]
  else
    goto <bb 5>; [67.00%]

  <bb 4> [local count: 116930483]:
  h (1);

  <bb 5> [local count: 354334800]:
  # x_2 = PHI <0(3), 1(4)>
  if (c_7(D) > a_10(D))
    goto <bb 6>; [33.00%]
  else
    goto <bb 7>; [67.00%]

  <bb 6> [local count: 116930483]:
  g1 ();

  <bb 7> [local count: 354334800]:
  x.2_1 = (int) x_2;
  h (x.2_1);

  <bb 8> [local count: 1073741824]:
  return;

}



;; Function u5 (u5, funcdef_no=11, decl_uid=3674, cgraph_uid=12, symbol_order=11)

void u5 (int a, int b)
{
  int d;
  int x;

  <bb 2> [local count: 1073741824]:
  if (a_4(D) < b_5(D))
    goto <bb 3>; [33.00%]
  else
    goto <bb 4>; [67.00%]

  <bb 3> [local count: 354334800]:
  h (1);

  <bb 4> [local count: 1073741824]:
  # x_1 = PHI <0(2), 1(3)>
  d_8 = b_5(D) - a_4(D);
  if (d_8 > 0)
    goto <bb 5>; [41.48%]
  else
    goto <bb 6>; [58.52%]

  <bb 5> [local count: 445388112]:
  g1 ();

  <bb 6> [local count: 1073741824]:
  h (x_1);
  return;

}



;; Function v1 (v1, funcdef_no=12, decl_uid=3682, cgraph_uid=13, symbol_order=12)

void v1 (int a, int b, int c, int k)
{
  int x;

  <bb 2> [local count: 1073741824]:
  if (a_5(D) < b_6(D))
    goto <bb 3>; [50.00%]
  else
    goto <bb 9>; [50.00%]

  <bb 3> [local count: 536870913]:
  if (k_8(D) != 0)
    goto <bb 4>; [50.00%]
  else
    goto <bb 5>; [50.00%]

  <bb 4> [local count: 268435456]:
  h (1);
  goto <bb 6>; [100.00%]

  <bb 5> [local count: 268435456]:
  h (2);

  <bb 6> [local count: 536870913]:
  # x_1 = PHI <a_5(D)(4), c_10(D)(5)>
  if (x_1 < b_6(D))
    goto <bb 7>; [33.00%]
  else
    goto <bb 8>; [67.00%]

  <bb 7> [local count: 177167400]:
  g1 ();

  <bb 8> [local count: 536870913]:
  h (x_1);

  <bb 9> [local count: 1073741824]:
  return;

}



;; Function v2 (v2, funcdef_no=13, decl_uid=3688, cgraph_uid=14, symbol_order=13)

void v2 (int a, int b, int k)
{
  int x;

  <bb 2> [local count: 1073741824]:
  h (k_7(D));
  if (a_4(D) < b_5(D))
    goto <bb 3>; [33.00%]
  else
    goto <bb 4>; [67.00%]

  <bb 3> [local count: 354334800]:
  h (1);

  <bb 4> [local count: 1073741824]:
  # x_1 = PHI <0(2), 1(3)>
  if (a_4(D) >= b_5(D))
    goto <bb 5>; [33.00%]
  else
    goto <bb 6>; [67.00%]

  <bb 5> [local count: 354334800]:
  g1 ();

  <bb 6> [local count: 1073741824]:
  h (x_1);
  return;

}



;; Function v3 (v3, funcdef_no=14, decl_uid=3694, cgraph_uid=15, symbol_order=14)

void v3 (int a, int k)
{
  int d;
  int x;

  <bb 2> [local count: 1073741824]:
  if (k_3(D) != 0)
    goto <bb 3>; [33.00%]
  else
    goto <bb 4>; [67.00%]

  <bb 3> [local count: 354334800]:
  h (1);

  <bb 4> [local count: 1073741824]:
  # x_1 = PHI <0(2), 1(3)>
  d_7 = a_6(D) + 1;
  h (d_7);
  g1 ();
  h (x_1);
  return;

}



;; Function v4 (v4, funcdef_no=15, decl_uid=3701, cgraph_uid=16, symbol_order=15)

void v4 (int a, int b, int k)
{
  int y;
  int _1;

  <bb 2> [local count: 1073741824]:
  if (k_5(D) != 0)
    goto <bb 3>; [50.00%]
  else
    goto <bb 4>; [50.00%]

  <bb 3> [local count: 536870913]:
  h (1);
  goto <bb 5>; [100.00%]

  <bb 4> [local count: 536870913]:
  h (2);

  <bb 5> [local count: 1073741824]:
  # y_2 = PHI <a_8(D)(3), b_9(D)(4)>
  if (y_2 == a_8(D))
    goto <bb 6>; [20.24%]
  else
    goto <bb 7>; [79.76%]

  <bb 6> [local count: 217325344]:
  g1 ();

  <bb 7> [local count: 1073741824]:
  _1 = y_2 + a_8(D);
  h (_1);
  return;

}


