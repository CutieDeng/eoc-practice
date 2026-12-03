
;; Function m1 (m1, funcdef_no=0, decl_uid=3611, cgraph_uid=1, symbol_order=0)

void m1 (int y)
{
  int t;
  int a;

  a = y * 3;
  h (a);
  t = a + 1;
  h (t);
  if (t == 5) goto <D.3651>; else goto <D.3652>;
  <D.3651>:
  g1 ();
  <D.3652>:
  return;
}



;; Function m2 (m2, funcdef_no=1, decl_uid=3616, cgraph_uid=2, symbol_order=1)

void m2 (int y)
{
  int t;
  int a;

  a = y * 5;
  h (a);
  t = a + -2;
  h (t);
  if (t == 1) goto <D.3653>; else goto <D.3654>;
  <D.3653>:
  g1 ();
  <D.3654>:
  return;
}



;; Function m3 (m3, funcdef_no=2, decl_uid=3621, cgraph_uid=3, symbol_order=2)

void m3 (int y)
{
  int t;
  int a;

  a = -y;
  h (a);
  t = a + 3;
  h (t);
  if (t == 3) goto <D.3655>; else goto <D.3656>;
  <D.3655>:
  g1 ();
  <D.3656>:
  return;
}



;; Function m4 (m4, funcdef_no=3, decl_uid=3626, cgraph_uid=4, symbol_order=3)

void m4 (unsigned char c)
{
  int t;
  int a;

  a = (int) c;
  h (a);
  t = a + 1;
  h (t);
  if (t > 300) goto <D.3657>; else goto <D.3658>;
  <D.3657>:
  g1 ();
  <D.3658>:
  return;
}



;; Function m5 (m5, funcdef_no=4, decl_uid=3632, cgraph_uid=5, symbol_order=4)

void m5 (int y, int z)
{
  int t;
  int a;

  a = y * z;
  h (a);
  t = a * 4;
  h (t);
  if (t == 2) goto <D.3659>; else goto <D.3660>;
  <D.3659>:
  g1 ();
  <D.3660>:
  return;
}



;; Function m6 (m6, funcdef_no=5, decl_uid=3637, cgraph_uid=6, symbol_order=5)

void m6 (int y)
{
  int t;

  t = y * 6;
  h (t);
  if (t == 9) goto <D.3661>; else goto <D.3662>;
  <D.3661>:
  g1 ();
  <D.3662>:
  return;
}



;; Function m7 (m7, funcdef_no=6, decl_uid=3641, cgraph_uid=7, symbol_order=6)

void m7 (int y)
{
  int t;
  int a;

  a = ABS_EXPR <y>;
  h (a);
  t = a + 1;
  h (t);
  if (t == 0) goto <D.3663>; else goto <D.3664>;
  <D.3663>:
  g1 ();
  <D.3664>:
  return;
}



;; Function m8 (m8, funcdef_no=7, decl_uid=3646, cgraph_uid=8, symbol_order=7)

void m8 (int y)
{
  int t;
  int a;

  a = MAX_EXPR <y, 10>;
  h (a);
  t = a + -10;
  h (t);
  if (t < 0) goto <D.3665>; else goto <D.3666>;
  <D.3665>:
  g1 ();
  <D.3666>:
  return;
}


