
;; Function t1 (t1, funcdef_no=0, decl_uid=4469, cgraph_uid=1, symbol_order=0)

void t1 (int s, int c)
{
  _1 = c * s;
  use (_1);
  _2 = c + 1;
  _3 = s * _2;
  use (_3);
  _4 = c + 2;
  _5 = s * _4;
  use (_5);
  return;
}



;; Function t2 (t2, funcdef_no=1, decl_uid=4472, cgraph_uid=2, symbol_order=1)

void t2 (int c)
{
  _1 = c * 7;
  use (_1);
  _2 = c + 2;
  _3 = _2 * 7;
  use (_3);
  _4 = c + 5;
  _5 = _4 * 7;
  use (_5);
  return;
}



;; Function t3 (t3, funcdef_no=2, decl_uid=4476, cgraph_uid=3, symbol_order=2)

void t3 (unsigned int s, unsigned int c)
{
  _1 = c * s;
  usu (_1);
  _2 = c + 3;
  _3 = s * _2;
  usu (_3);
  _4 = c + 6;
  _5 = s * _4;
  usu (_5);
  return;
}



;; Function t4 (t4, funcdef_no=3, decl_uid=4479, cgraph_uid=4, symbol_order=3)

void t4 (int c)
{
  _1 = c * -5;
  use (_1);
  _2 = c + 1;
  _3 = _2 * 5;
  use (_3);
  return;
}



;; Function t5 (t5, funcdef_no=4, decl_uid=4483, cgraph_uid=5, symbol_order=4)

void t5 (int c, long int s)
{
  _1 = (long int) c;
  _2 = s * _1;
  usel (_2);
  _3 = c + 1;
  _4 = (long int) _3;
  _5 = s * _4;
  usel (_5);
  return;
}



;; Function t6 (t6, funcdef_no=5, decl_uid=4488, cgraph_uid=6, symbol_order=5)

void t6 (int s, int c, int n)
{
  int i;

  i = 0;
  goto <D.4494>;
  <D.4493>:
  _1 = c + i;
  _2 = s * _1;
  use (_2);
  i = i + 1;
  <D.4494>:
  if (i < n) goto <D.4493>; else goto <D.4491>;
  <D.4491>:
  return;
}



;; Function t7 (t7, funcdef_no=6, decl_uid=4497, cgraph_uid=7, symbol_order=6)

void t7 (long int * p, long int i)
{
  i.0_1 = (long unsigned int) i;
  _2 = i.0_1 * 8;
  _3 = p + _2;
  _4 = *_3;
  usel (_4);
  i.1_5 = (sizetype) i;
  _6 = i.1_5 + 1;
  _7 = _6 * 8;
  _8 = p + _7;
  _9 = *_8;
  usel (_9);
  i.2_10 = (sizetype) i;
  _11 = i.2_10 + 2;
  _12 = _11 * 8;
  _13 = p + _12;
  _14 = *_13;
  usel (_14);
  return;
}



;; Function sq1 (sq1, funcdef_no=7, decl_uid=4504, cgraph_uid=8, symbol_order=7)

int sq1 (struct S * p, int i)
{
  int D.4514;

  _1 = p->a[i];
  _2 = i + 1;
  _3 = p->a[_2];
  _4 = _1 + _3;
  _5 = i + 2;
  _6 = p->a[_5];
  D.4514 = _4 + _6;
  goto <D.4515>;
  <D.4515>:
  return D.4514;
}



;; Function sq2 (sq2, funcdef_no=8, decl_uid=4509, cgraph_uid=9, symbol_order=8)

int sq2 (int s, int c, int d)
{
  int u;
  int t;
  int D.4519;

  t = c * s;
  if (d != 0) goto <D.4516>; else goto <D.4517>;
  <D.4516>:
  u = c + 1;
  goto <D.4518>;
  <D.4517>:
  u = c + 2;
  <D.4518>:
  _1 = u * s;
  D.4519 = t + _1;
  goto <D.4520>;
  <D.4520>:
  return D.4519;
}


