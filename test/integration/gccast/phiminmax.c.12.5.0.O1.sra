
;; Function v1 (v1, funcdef_no=0, decl_uid=3606, cgraph_uid=1, symbol_order=0)

int v1 (int a, int b)
{
  int r;

  <bb 2> [local count: 1073741824]:
  return a_3(D);

}



;; Function v2 (v2, funcdef_no=1, decl_uid=3610, cgraph_uid=2, symbol_order=1)

int v2 (int a)
{
  <bb 2> [local count: 1073741824]:
  return a_1(D);

}



;; Function v3 (v3, funcdef_no=2, decl_uid=3615, cgraph_uid=3, symbol_order=2)

int v3 (int x, int y)
{
  int r;

  <bb 2> [local count: 1073741824]:
  r_4 = y_2(D) + x_3(D);
  return r_4;

}



;; Function v4 (v4, funcdef_no=3, decl_uid=3620, cgraph_uid=4, symbol_order=3)

int v4 (int x, int y)
{
  int r;

  <bb 2> [local count: 1073741824]:
  r_4 = x_2(D) * y_3(D);
  return r_4;

}



;; Function v5 (v5, funcdef_no=4, decl_uid=3625, cgraph_uid=5, symbol_order=4)

unsigned int v5 (unsigned int x, int y)
{
  unsigned int r;

  <bb 2> [local count: 1073741824]:
  r_4 = x_2(D) << y_3(D);
  return r_4;

}



;; Function v6 (v6, funcdef_no=5, decl_uid=3629, cgraph_uid=6, symbol_order=5)

int v6 (int a)
{
  int i;
  _Bool _1;
  int _4;

  <bb 2> [local count: 1073741824]:
  _1 = a_3(D) != 0;
  _4 = (int) _1;
  return _4;

}



;; Function v8 (v8, funcdef_no=6, decl_uid=3633, cgraph_uid=7, symbol_order=6)

int v8 (unsigned int n)
{
  unsigned int u;
  int _4;

  <bb 2> [local count: 1073741824]:
  u_3 = n_2(D) + 4294967295;
  _4 = (int) u_3;
  return _4;

}



;; Function m1 (m1, funcdef_no=7, decl_uid=3638, cgraph_uid=8, symbol_order=7)

int m1 (int a, int b)
{
  int _2;

  <bb 2> [local count: 1073741824]:
  _2 = MIN_EXPR <b_1(D), a_3(D)>;
  return _2;

}



;; Function m2 (m2, funcdef_no=8, decl_uid=3643, cgraph_uid=9, symbol_order=8)

int m2 (int a, int b)
{
  int _2;

  <bb 2> [local count: 1073741824]:
  _2 = MAX_EXPR <b_1(D), a_3(D)>;
  return _2;

}



;; Function m3 (m3, funcdef_no=9, decl_uid=3647, cgraph_uid=10, symbol_order=9)

int m3 (int a)
{
  int _1;

  <bb 2> [local count: 1073741824]:
  _1 = MIN_EXPR <a_2(D), 10>;
  return _1;

}



;; Function m4 (m4, funcdef_no=10, decl_uid=3651, cgraph_uid=11, symbol_order=10)

int m4 (int a)
{
  int _1;

  <bb 2> [local count: 1073741824]:
  _1 = MIN_EXPR <a_2(D), 9>;
  return _1;

}



;; Function m5 (m5, funcdef_no=11, decl_uid=3655, cgraph_uid=12, symbol_order=11)

unsigned int m5 (unsigned int a)
{
  unsigned int _1;

  <bb 2> [local count: 1073741824]:
  _1 = MAX_EXPR <a_2(D), 1>;
  return _1;

}



;; Function m6 (m6, funcdef_no=12, decl_uid=3659, cgraph_uid=13, symbol_order=12)

int m6 (int a)
{
  int x;
  int _1;

  <bb 2> [local count: 1073741824]:
  x_3 = MAX_EXPR <a_2(D), 5>;
  _1 = MIN_EXPR <x_3, 100>;
  return _1;

}



;; Function m7 (m7, funcdef_no=13, decl_uid=3664, cgraph_uid=14, symbol_order=13)

int m7 (int a, int b)
{
  int _2;

  <bb 2> [local count: 1073741824]:
  _2 = MAX_EXPR <a_1(D), b_3(D)>;
  return _2;

}



;; Function m8 (m8, funcdef_no=14, decl_uid=3668, cgraph_uid=15, symbol_order=14)

unsigned int m8 (unsigned int a)
{
  unsigned int _2;

  <bb 2> [local count: 1073741824]:
  _2 = MAX_EXPR <a_1(D), 1>;
  return _2;

}



;; Function a3 (a3, funcdef_no=15, decl_uid=3672, cgraph_uid=16, symbol_order=15)

int a3 (int a)
{
  <bb 2> [local count: 1073741824]:
  return a_1(D);

}



;; Function a4 (a4, funcdef_no=16, decl_uid=3676, cgraph_uid=17, symbol_order=16)

int a4 (int x)
{
  int r;

  <bb 2> [local count: 1073741824]:
  if (x_2(D) <= 0)
    goto <bb 3>; [41.00%]
  else
    goto <bb 4>; [59.00%]

  <bb 3> [local count: 440234144]:
  r_3 = -x_2(D);

  <bb 4> [local count: 1073741824]:
  # r_1 = PHI <0(2), r_3(3)>
  return r_1;

}



;; Function n1 (n1, funcdef_no=17, decl_uid=3681, cgraph_uid=18, symbol_order=17)

int n1 (int a, int b)
{
  int r;

  <bb 2> [local count: 1073741824]:
  if (a_2(D) != b_3(D))
    goto <bb 3>; [66.00%]
  else
    goto <bb 4>; [34.00%]

  <bb 3> [local count: 708669601]:
  r_4 = a_2(D) - b_3(D);

  <bb 4> [local count: 1073741824]:
  # r_1 = PHI <0(2), r_4(3)>
  return r_1;

}



;; Function n2 (n2, funcdef_no=18, decl_uid=3686, cgraph_uid=19, symbol_order=18)

int n2 (int a, int b)
{
  int r;

  <bb 2> [local count: 1073741824]:
  if (a_2(D) != b_3(D))
    goto <bb 3>; [66.00%]
  else
    goto <bb 4>; [34.00%]

  <bb 3> [local count: 708669601]:
  r_4 = a_2(D) & b_3(D);

  <bb 4> [local count: 1073741824]:
  # r_1 = PHI <a_2(D)(2), r_4(3)>
  return r_1;

}



;; Function x1 (x1, funcdef_no=19, decl_uid=3692, cgraph_uid=20, symbol_order=19)

int x1 (int a, int b, int c)
{
  int r;

  <bb 2> [local count: 1073741824]:
  if (a_2(D) < b_3(D))
    goto <bb 3>; [50.00%]
  else
    goto <bb 4>; [50.00%]

  <bb 3> [local count: 536870913]:
  r_6 = MIN_EXPR <a_2(D), c_4(D)>;
  goto <bb 5>; [100.00%]

  <bb 4> [local count: 536870913]:
  r_5 = MIN_EXPR <b_3(D), c_4(D)>;

  <bb 5> [local count: 1073741824]:
  # r_1 = PHI <r_6(3), r_5(4)>
  return r_1;

}



;; Function x2 (x2, funcdef_no=20, decl_uid=3696, cgraph_uid=21, symbol_order=20)

int x2 (int a)
{
  int r;
  int _1;

  <bb 2> [local count: 1073741824]:
  r_3 = MIN_EXPR <a_2(D), 20>;
  _1 = MAX_EXPR <r_3, 10>;
  return _1;

}



;; Function p1 (p1, funcdef_no=21, decl_uid=3701, cgraph_uid=22, symbol_order=21)

unsigned int p1 (unsigned int x, int y)
{
  unsigned int r;
  int _1;

  <bb 2> [local count: 1073741824]:
  _1 = y_4(D) & 31;
  r_5 = x_3(D) << _1;
  return r_5;

}



;; Function z1 (z1, funcdef_no=22, decl_uid=3707, cgraph_uid=23, symbol_order=22)

int z1 (_Bool f, int x, int y)
{
  int r;

  <bb 2> [local count: 1073741824]:
  if (f_3(D) != 0)
    goto <bb 3>; [50.00%]
  else
    goto <bb 4>; [50.00%]

  <bb 3> [local count: 536870913]:
  r_5 = y_2(D) + x_4(D);

  <bb 4> [local count: 1073741824]:
  # r_1 = PHI <y_2(D)(2), r_5(3)>
  return r_1;

}



;; Function c1 (c1, funcdef_no=23, decl_uid=3711, cgraph_uid=24, symbol_order=23)

unsigned int c1 (unsigned int a)
{
  unsigned int r;

  <bb 2> [local count: 1073741824]:
  if (a_2(D) > 1)
    goto <bb 3>; [59.00%]
  else
    goto <bb 4>; [41.00%]

  <bb 3> [local count: 633507681]:

  <bb 4> [local count: 1073741824]:
  # r_1 = PHI <a_2(D)(2), 0(3)>
  return r_1;

}


