
;; Function o1 (o1, funcdef_no=0, decl_uid=4468, cgraph_uid=1, symbol_order=0)

void o1 (unsigned int a)
{
  unsigned int b;

  b = a + 1;
  b.0_1 = (int) b;
  h (b.0_1);
  if (b < a) goto <D.4496>; else goto <D.4497>;
  <D.4496>:
  h (1);
  if (a != 4294967295) goto <D.4498>; else goto <D.4499>;
  <D.4498>:
  g1 ();
  <D.4499>:
  <D.4497>:
  return;
}



;; Function o2 (o2, funcdef_no=1, decl_uid=4472, cgraph_uid=2, symbol_order=1)

void o2 (unsigned int a)
{
  unsigned int b;

  b = a + 3;
  b.1_1 = (int) b;
  h (b.1_1);
  if (b < a) goto <D.4500>; else goto <D.4501>;
  <D.4500>:
  h (1);
  if (a <= 4294967279) goto <D.4502>; else goto <D.4503>;
  <D.4502>:
  g1 ();
  <D.4503>:
  <D.4501>:
  return;
}



;; Function o3 (o3, funcdef_no=2, decl_uid=4476, cgraph_uid=3, symbol_order=2)

void o3 (unsigned int a)
{
  unsigned int b;

  b = a + 4294967295;
  b.2_1 = (int) b;
  h (b.2_1);
  if (b > a) goto <D.4504>; else goto <D.4505>;
  <D.4504>:
  h (1);
  if (a != 0) goto <D.4506>; else goto <D.4507>;
  <D.4506>:
  g1 ();
  <D.4507>:
  <D.4505>:
  return;
}



;; Function o4 (o4, funcdef_no=3, decl_uid=4480, cgraph_uid=4, symbol_order=3)

void o4 (unsigned int a)
{
  unsigned int b;

  b = a + 1;
  b.3_1 = (int) b;
  h (b.3_1);
  if (b > a) goto <D.4508>; else goto <D.4509>;
  <D.4508>:
  h (1);
  if (a == 4294967295) goto <D.4510>; else goto <D.4511>;
  <D.4510>:
  g1 ();
  <D.4511>:
  <D.4509>:
  return;
}



;; Function o5 (o5, funcdef_no=4, decl_uid=4484, cgraph_uid=5, symbol_order=4)

void o5 (int a)
{
  int b;

  b = a + 1;
  h (b);
  if (b < a) goto <D.4512>; else goto <D.4513>;
  <D.4512>:
  h (1);
  if (a != 2147483647) goto <D.4514>; else goto <D.4515>;
  <D.4514>:
  g1 ();
  <D.4515>:
  <D.4513>:
  return;
}



;; Function o6 (o6, funcdef_no=5, decl_uid=4488, cgraph_uid=6, symbol_order=5)

void o6 (unsigned int a)
{
  unsigned int b;

  b = a + 5;
  b.4_1 = (int) b;
  h (b.4_1);
  if (a > b) goto <D.4516>; else goto <D.4517>;
  <D.4516>:
  h (1);
  if (a <= 4294967289) goto <D.4518>; else goto <D.4519>;
  <D.4518>:
  g1 ();
  <D.4519>:
  <D.4517>:
  return;
}



;; Function o7 (o7, funcdef_no=6, decl_uid=4492, cgraph_uid=7, symbol_order=6)

void o7 (unsigned int a)
{
  unsigned int b;

  b = a + 3;
  b.5_1 = (int) b;
  h (b.5_1);
  if (b < a) goto <D.4520>; else goto <D.4521>;
  <D.4520>:
  h (1);
  if (b > 2) goto <D.4522>; else goto <D.4523>;
  <D.4522>:
  g1 ();
  <D.4523>:
  <D.4521>:
  return;
}


