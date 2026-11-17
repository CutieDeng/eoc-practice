
;; Function s1 (s1, funcdef_no=0, decl_uid=4466, cgraph_uid=1, symbol_order=0)

void s1 (unsigned int * a, int n)
{
  int D.4487;

  D.4487 = n / 32;
  _1 = (long unsigned int) D.4487;
  _2 = _1 * 4;
  _3 = a + _2;
  _4 = *_3;
  _5 = n & 31;
  _6 = 1 << _5;
  _7 = (long unsigned int) D.4487;
  _8 = _7 * 4;
  _9 = a + _8;
  _10 = _4 | _6;
  *_9 = _10;
  return;
}



;; Function s2 (s2, funcdef_no=1, decl_uid=4469, cgraph_uid=2, symbol_order=1)

void s2 (struct S * p)
{
  _1 = p->x;
  _2 = _1 * 3;
  p->x = _2;
  return;
}



;; Function s3 (s3, funcdef_no=2, decl_uid=4473, cgraph_uid=3, symbol_order=2)

void s3 (struct S * p, int n)
{
  _1 = n & 3;
  _2 = p->bits[_1];
  _3 = n & 3;
  _4 = _2 ^ 5;
  p->bits[_3] = _4;
  return;
}



;; Function s4 (s4, funcdef_no=3, decl_uid=4477, cgraph_uid=4, symbol_order=3)

int s4 (int * a, int i)
{
  int D.4489;
  int i.1;

  i.0_1 = i;
  i = i.0_1 + 1;
  i.1 = i.0_1;
  _2 = (long unsigned int) i.1;
  _3 = _2 * 4;
  _4 = a + _3;
  _5 = *_4;
  _6 = (long unsigned int) i.1;
  _7 = _6 * 4;
  _8 = a + _7;
  _9 = _5 + 3;
  *_8 = _9;
  D.4489 = i;
  goto <D.4490>;
  <D.4490>:
  return D.4489;
}



;; Function s5 (s5, funcdef_no=4, decl_uid=4480, cgraph_uid=5, symbol_order=4)

void s5 (int * * pp)
{
  int * D.4491;

  _1 = *pp;
  _2 = _1;
  _3 = _2 + 4;
  *pp = _3;
  D.4491 = _2;
  _4 = *D.4491;
  _5 = _4 + 1;
  *D.4491 = _5;
  return;
}



;; Function s6 (s6, funcdef_no=5, decl_uid=4484, cgraph_uid=6, symbol_order=5)

int s6 (struct S * p, int i)
{
  int D.4493;
  int i.3;

  i.2_1 = i;
  i = i.2_1 + 1;
  i.3 = i.2_1;
  _2 = (long unsigned int) i.3;
  _3 = _2 * 20;
  _4 = p + _3;
  _5 = _4->x;
  _6 = (long unsigned int) i.3;
  _7 = _6 * 20;
  _8 = p + _7;
  _9 = _5 + -2;
  _8->x = _9;
  D.4493 = i;
  goto <D.4494>;
  <D.4494>:
  return D.4493;
}


