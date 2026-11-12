
;; Function e1 (e1, funcdef_no=0, decl_uid=4464, cgraph_uid=1, symbol_order=0)

unsigned int e1 (unsigned int * a)
{
  unsigned int D.4524;

  _1 = a + 16;
  g (_1);
  D.4524 = *a;
  goto <D.4525>;
  <D.4525>:
  return D.4524;
}



;; Function e2 (e2, funcdef_no=1, decl_uid=4468, cgraph_uid=2, symbol_order=1)

unsigned int * e2 (unsigned int * a, int f)
{
  unsigned int * p;
  unsigned int * D.4528;

  p = a + 16;
  if (f != 0) goto <D.4526>; else goto <D.4527>;
  <D.4526>:
  p = a + 32;
  <D.4527>:
  g (p);
  D.4528 = p;
  goto <D.4529>;
  <D.4529>:
  return D.4528;
}



;; Function e3 (e3, funcdef_no=2, decl_uid=4474, cgraph_uid=3, symbol_order=2)

unsigned int e3 (unsigned int * a, unsigned int * b, int n)
{
  int i;
  unsigned int u;
  unsigned int s;
  unsigned int D.4530;

  s = 0;
  u = 1;
  i = 0;
  goto <D.4482>;
  <D.4481>:
  _1 = s + u;
  _2 = (long unsigned int) i;
  _3 = _2 * 4;
  _4 = a + _3;
  _5 = *_4;
  _6 = _1 + _5;
  _7 = (long unsigned int) i;
  _8 = _7 * 4;
  _9 = b + _8;
  _10 = *_9;
  _11 = _6 + _10;
  _12 = (sizetype) i;
  _13 = _12 + 1;
  _14 = _13 * 4;
  _15 = a + _14;
  _16 = *_15;
  _17 = _11 + _16;
  _18 = (sizetype) i;
  _19 = _18 + 1;
  _20 = _19 * 4;
  _21 = b + _20;
  _22 = *_21;
  s = _17 + _22;
  u = u * 3;
  i = i + 1;
  <D.4482>:
  if (i < n) goto <D.4481>; else goto <D.4479>;
  <D.4479>:
  D.4530 = s;
  goto <D.4531>;
  <D.4531>:
  return D.4530;
}



;; Function e4 (e4, funcdef_no=3, decl_uid=4485, cgraph_uid=4, symbol_order=3)

unsigned int * e4 (unsigned int * a, int n)
{
  int i;
  unsigned int * p;
  unsigned int * D.4532;

  p = a + 8;
  i = 0;
  goto <D.4492>;
  <D.4491>:
  g (p);
  i = i + 1;
  <D.4492>:
  if (i < n) goto <D.4491>; else goto <D.4489>;
  <D.4489>:
  D.4532 = p;
  goto <D.4533>;
  <D.4533>:
  return D.4532;
}



;; Function e9 (e9, funcdef_no=4, decl_uid=4496, cgraph_uid=5, symbol_order=4)

void e9 (unsigned int * a, int f, int n)
{
  unsigned int * p;
  int i;

  i = 0;
  goto <D.4503>;
  <D.4502>:
  if (f != 0) goto <D.4534>; else goto <D.4535>;
  <D.4534>:
  p = a + 16;
  goto <D.4536>;
  <D.4535>:
  p = a + 32;
  <D.4536>:
  if (p == 0B) goto <D.4537>; else goto <D.4538>;
  <D.4537>:
  g (a);
  <D.4538>:
  g (p);
  i = i + 1;
  <D.4503>:
  if (i < n) goto <D.4502>; else goto <D.4500>;
  <D.4500>:
  return;
}



;; Function e12 (e12, funcdef_no=5, decl_uid=4505, cgraph_uid=6, symbol_order=5)

void e12 (unsigned int * * b)
{
  unsigned int * p;
  int i;

  i = 0;
  goto <D.4512>;
  <D.4511>:
  _1 = (long unsigned int) i;
  _2 = _1 * 8;
  _3 = b + _2;
  _4 = *_3;
  p = _4 + 16;
  if (p == 0B) goto <D.4539>; else goto <D.4540>;
  <D.4539>:
  _5 = *b;
  g (_5);
  <D.4540>:
  g (p);
  i = i + 1;
  <D.4512>:
  if (i <= 1) goto <D.4511>; else goto <D.4509>;
  <D.4509>:
  return;
}



;; Function e13 (e13, funcdef_no=6, decl_uid=4515, cgraph_uid=7, symbol_order=6)

void e13 (unsigned int * * b, int f)
{
  unsigned int * p;
  int i;

  i = 0;
  goto <D.4522>;
  <D.4521>:
  if (f != 0) goto <D.4541>; else goto <D.4542>;
  <D.4541>:
  _1 = (long unsigned int) i;
  _2 = _1 * 8;
  _3 = b + _2;
  _4 = *_3;
  p = _4 + 16;
  goto <D.4543>;
  <D.4542>:
  _5 = (long unsigned int) i;
  _6 = _5 * 8;
  _7 = b + _6;
  _8 = *_7;
  p = _8 + 32;
  <D.4543>:
  if (p == 0B) goto <D.4544>; else goto <D.4545>;
  <D.4544>:
  _9 = *b;
  g (_9);
  <D.4545>:
  g (p);
  i = i + 1;
  <D.4522>:
  if (i <= 1) goto <D.4521>; else goto <D.4519>;
  <D.4519>:
  return;
}


