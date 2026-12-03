
;; Function s1 (s1, funcdef_no=0, decl_uid=4468, cgraph_uid=1, symbol_order=0)

void s1 (unsigned int a)
{
  unsigned int b;

  if (a <= 99) goto <D.4512>; else goto <D.4513>;
  <D.4512>:
  b = a + 1;
  b.0_1 = (int) b;
  h (b.0_1);
  if (b <= a) goto <D.4514>; else goto <D.4515>;
  <D.4514>:
  g1 ();
  <D.4515>:
  <D.4513>:
  return;
}



;; Function s2 (s2, funcdef_no=1, decl_uid=4472, cgraph_uid=2, symbol_order=1)

void s2 (unsigned int a)
{
  unsigned int b;

  b = a + 1;
  b.1_1 = (int) b;
  h (b.1_1);
  if (a > 50) goto <D.4516>; else goto <D.4517>;
  <D.4516>:
  if (a > b) goto <D.4518>; else goto <D.4519>;
  <D.4518>:
  g1 ();
  <D.4519>:
  <D.4517>:
  return;
}



;; Function s3 (s3, funcdef_no=2, decl_uid=4476, cgraph_uid=3, symbol_order=2)

void s3 (unsigned int a)
{
  unsigned int b;

  if (a <= 9) goto <D.4520>; else goto <D.4521>;
  <D.4520>:
  b = a + 5;
  b.2_1 = (int) b;
  h (b.2_1);
  if (b < a) goto <D.4522>; else goto <D.4523>;
  <D.4522>:
  g1 ();
  <D.4523>:
  <D.4521>:
  return;
}



;; Function s4 (s4, funcdef_no=3, decl_uid=4481, cgraph_uid=4, symbol_order=3)

void s4 (int a, int b)
{
  if (b >= 0) goto <D.4524>; else goto <D.4525>;
  <D.4524>:
  if (b <= 10) goto <D.4526>; else goto <D.4527>;
  <D.4526>:
  h (0);
  if (a < b) goto <D.4528>; else goto <D.4529>;
  <D.4528>:
  h (1);
  if (a > 20) goto <D.4530>; else goto <D.4531>;
  <D.4530>:
  g1 ();
  <D.4531>:
  <D.4529>:
  <D.4527>:
  <D.4525>:
  return;
}



;; Function s5 (s5, funcdef_no=4, decl_uid=4486, cgraph_uid=5, symbol_order=4)

void s5 (int a, int b, int c)
{
  if (a == b) goto <D.4532>; else goto <D.4533>;
  <D.4532>:
  h (0);
  if (c == a) goto <D.4534>; else goto <D.4535>;
  <D.4534>:
  h (1);
  if (b != c) goto <D.4536>; else goto <D.4537>;
  <D.4536>:
  g1 ();
  <D.4537>:
  <D.4535>:
  <D.4533>:
  return;
}



;; Function s6 (s6, funcdef_no=5, decl_uid=4490, cgraph_uid=6, symbol_order=5)

void s6 (int a, int b)
{
  if (a <= b) goto <D.4538>; else goto <D.4539>;
  <D.4538>:
  h (0);
  if (b < a) goto <D.4540>; else goto <D.4541>;
  <D.4540>:
  g1 ();
  <D.4541>:
  <D.4539>:
  return;
}



;; Function s7 (s7, funcdef_no=6, decl_uid=4494, cgraph_uid=7, symbol_order=6)

void s7 (int a, int b)
{
  int d;

  if (b > a) goto <D.4542>; else goto <D.4543>;
  <D.4542>:
  d = b - a;
  h (d);
  if (d <= 0) goto <D.4544>; else goto <D.4545>;
  <D.4544>:
  g1 ();
  <D.4545>:
  <D.4543>:
  return;
}



;; Function s8 (s8, funcdef_no=7, decl_uid=4499, cgraph_uid=8, symbol_order=7)

void s8 (int * p, int * q)
{
  if (p == q) goto <D.4546>; else goto <D.4547>;
  <D.4546>:
  h (0);
  if (p != q) goto <D.4548>; else goto <D.4549>;
  <D.4548>:
  g1 ();
  <D.4549>:
  <D.4547>:
  return;
}



;; Function s9 (s9, funcdef_no=8, decl_uid=4504, cgraph_uid=9, symbol_order=8)

void s9 (unsigned int a, unsigned int b, unsigned int c)
{
  if (a < b) goto <D.4550>; else goto <D.4551>;
  <D.4550>:
  h (0);
  if (b < c) goto <D.4552>; else goto <D.4553>;
  <D.4552>:
  h (1);
  if (a < c) goto <D.4554>; else goto <D.4555>;
  <D.4554>:
  g1 ();
  goto <D.4556>;
  <D.4555>:
  g2 ();
  <D.4556>:
  <D.4553>:
  <D.4551>:
  return;
}



;; Function s10 (s10, funcdef_no=9, decl_uid=4508, cgraph_uid=10, symbol_order=9)

void s10 (int a, int b)
{
  int d;

  if (a < b) goto <D.4557>; else goto <D.4558>;
  <D.4557>:
  d = b + 3;
  h (d);
  if (d <= a) goto <D.4559>; else goto <D.4560>;
  <D.4559>:
  g1 ();
  <D.4560>:
  <D.4558>:
  return;
}


