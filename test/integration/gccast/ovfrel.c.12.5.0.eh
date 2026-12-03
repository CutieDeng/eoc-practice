
;; Function o1 (o1, funcdef_no=0, decl_uid=3611, cgraph_uid=1, symbol_order=0)

void o1 (unsigned int a)
{
  unsigned int b;

  b = a + 1;
  b.0_1 = (int) b;
  h (b.0_1);
  if (b < a) goto <D.3639>; else goto <D.3640>;
  <D.3639>:
  h (1);
  if (a != 4294967295) goto <D.3641>; else goto <D.3642>;
  <D.3641>:
  g1 ();
  <D.3642>:
  <D.3640>:
  return;
}



;; Function o2 (o2, funcdef_no=1, decl_uid=3615, cgraph_uid=2, symbol_order=1)

void o2 (unsigned int a)
{
  unsigned int b;

  b = a + 3;
  b.1_1 = (int) b;
  h (b.1_1);
  if (b < a) goto <D.3643>; else goto <D.3644>;
  <D.3643>:
  h (1);
  if (a <= 4294967279) goto <D.3645>; else goto <D.3646>;
  <D.3645>:
  g1 ();
  <D.3646>:
  <D.3644>:
  return;
}



;; Function o3 (o3, funcdef_no=2, decl_uid=3619, cgraph_uid=3, symbol_order=2)

void o3 (unsigned int a)
{
  unsigned int b;

  b = a + 4294967295;
  b.2_1 = (int) b;
  h (b.2_1);
  if (b > a) goto <D.3647>; else goto <D.3648>;
  <D.3647>:
  h (1);
  if (a != 0) goto <D.3649>; else goto <D.3650>;
  <D.3649>:
  g1 ();
  <D.3650>:
  <D.3648>:
  return;
}



;; Function o4 (o4, funcdef_no=3, decl_uid=3623, cgraph_uid=4, symbol_order=3)

void o4 (unsigned int a)
{
  unsigned int b;

  b = a + 1;
  b.3_1 = (int) b;
  h (b.3_1);
  if (b > a) goto <D.3651>; else goto <D.3652>;
  <D.3651>:
  h (1);
  if (a == 4294967295) goto <D.3653>; else goto <D.3654>;
  <D.3653>:
  g1 ();
  <D.3654>:
  <D.3652>:
  return;
}



;; Function o5 (o5, funcdef_no=4, decl_uid=3627, cgraph_uid=5, symbol_order=4)

void o5 (int a)
{
  int b;

  b = a + 1;
  h (b);
  if (b < a) goto <D.3655>; else goto <D.3656>;
  <D.3655>:
  h (1);
  if (a != 2147483647) goto <D.3657>; else goto <D.3658>;
  <D.3657>:
  g1 ();
  <D.3658>:
  <D.3656>:
  return;
}



;; Function o6 (o6, funcdef_no=5, decl_uid=3631, cgraph_uid=6, symbol_order=5)

void o6 (unsigned int a)
{
  unsigned int b;

  b = a + 5;
  b.4_1 = (int) b;
  h (b.4_1);
  if (a > b) goto <D.3659>; else goto <D.3660>;
  <D.3659>:
  h (1);
  if (a <= 4294967289) goto <D.3661>; else goto <D.3662>;
  <D.3661>:
  g1 ();
  <D.3662>:
  <D.3660>:
  return;
}



;; Function o7 (o7, funcdef_no=6, decl_uid=3635, cgraph_uid=7, symbol_order=6)

void o7 (unsigned int a)
{
  unsigned int b;

  b = a + 3;
  b.5_1 = (int) b;
  h (b.5_1);
  if (b < a) goto <D.3663>; else goto <D.3664>;
  <D.3663>:
  h (1);
  if (b > 2) goto <D.3665>; else goto <D.3666>;
  <D.3665>:
  g1 ();
  <D.3666>:
  <D.3664>:
  return;
}


