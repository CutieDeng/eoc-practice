
;; Function t1 (t1, funcdef_no=0, decl_uid=4462, cgraph_uid=1, symbol_order=0)

int t1 (int * p)
{
  int x;
  int D.4514;

  x = *p;
  if (p != 0B) goto <D.4512>; else goto <D.4513>;
  <D.4512>:
  D.4514 = x + 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4515>;
  <D.4513>:
  D.4514 = 0;
  goto <D.4515>;
  <D.4515>:
  return D.4514;
}



;; Function t2 (t2, funcdef_no=1, decl_uid=4468, cgraph_uid=2, symbol_order=1)

int t2 (int a, int b, int * q)
{
  int x;
  int D.4521;

  if (a != 0) goto <D.4516>; else goto <D.4517>;
  <D.4516>:
  x = 1;
  *q = b;
  goto <D.4518>;
  <D.4517>:
  x = 0;
  <D.4518>:
  if (x != 0) goto <D.4519>; else goto <D.4520>;
  <D.4519>:
  D.4521 = b * 3;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4522>;
  <D.4520>:
  D.4521 = b + 7;
  goto <D.4522>;
  <D.4522>:
  return D.4521;
}



;; Function t3 (t3, funcdef_no=2, decl_uid=4474, cgraph_uid=3, symbol_order=2)

int t3 (int a, int b, int * q)
{
  int k;
  int D.4526;

  if (a > 10) goto <D.4523>; else goto <D.4524>;
  <D.4523>:
  k = 1;
  *q = a;
  goto <D.4525>;
  <D.4524>:
  k = 2;
  <D.4525>:
  switch (k) <default: <D.4479>, case 1: <D.4477>, case 2: <D.4478>>
  <D.4477>:
  D.4526 = b * 5;
  goto <D.4527>;
  <D.4478>:
  D.4526 = b + -9;
  goto <D.4527>;
  <D.4479>:
  D.4526 = 0;
  goto <D.4527>;
  <D.4527>:
  return D.4526;
}



;; Function t4 (t4, funcdef_no=3, decl_uid=4484, cgraph_uid=4, symbol_order=3)

int t4 (int n, int * q, int * r)
{
  int v;
  int i;
  int s;
  int D.4533;

  s = 0;
  i = 0;
  goto <D.4492>;
  <D.4491>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = q + _2;
  v = *_3;
  if (v > 0) goto <D.4528>; else goto <D.4529>;
  <D.4528>:
  s = s + v;
  goto <D.4530>;
  <D.4529>:
  s = s + -1;
  <D.4530>:
  if (v > 0) goto <D.4531>; else goto <D.4532>;
  <D.4531>:
  _4 = (long unsigned int) i;
  _5 = _4 * 4;
  _6 = r + _5;
  *_6 = s;
  <D.4532>:
  i = i + 1;
  <D.4492>:
  if (i < n) goto <D.4491>; else goto <D.4489>;
  <D.4489>:
  D.4533 = s;
  goto <D.4534>;
  <D.4534>:
  return D.4533;
}



;; Function t5 (t5, funcdef_no=4, decl_uid=4496, cgraph_uid=5, symbol_order=4)

int t5 (int * p, int c, int d)
{
  int v;
  int D.4539;

  v = d;
  if (c != 0) goto <D.4535>; else goto <D.4536>;
  <D.4535>:
  v = *p;
  <D.4536>:
  if (p != 0B) goto <D.4537>; else goto <D.4538>;
  <D.4537>:
  D.4539 = v * 2;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4540>;
  <D.4538>:
  D.4539 = v + 3;
  goto <D.4540>;
  <D.4540>:
  return D.4539;
}



;; Function t6 (t6, funcdef_no=5, decl_uid=4502, cgraph_uid=6, symbol_order=5)

unsigned int t6 (unsigned int a, unsigned int b, unsigned int * q)
{
  unsigned int x;
  unsigned int D.4545;

  x = a & 1;
  if (x != 0) goto <D.4541>; else goto <D.4542>;
  <D.4541>:
  *q = b;
  <D.4542>:
  if (x == 0) goto <D.4543>; else goto <D.4544>;
  <D.4543>:
  D.4545 = b;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4546>;
  <D.4544>:
  D.4545 = a;
  goto <D.4546>;
  <D.4546>:
  return D.4545;
}



;; Function t7 (t7, funcdef_no=6, decl_uid=4508, cgraph_uid=7, symbol_order=6)

int t7 (int * p, int c, int d)
{
  int x;
  int D.4551;

  x = d;
  if (c != 0) goto <D.4547>; else goto <D.4548>;
  <D.4547>:
  x = *p;
  <D.4548>:
  if (p != 0B) goto <D.4549>; else goto <D.4550>;
  <D.4549>:
  D.4551 = x;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4552>;
  <D.4550>:
  D.4551 = d + 1;
  goto <D.4552>;
  <D.4552>:
  return D.4551;
}


