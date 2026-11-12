
;; Function l1 (l1, funcdef_no=0, decl_uid=4465, cgraph_uid=1, symbol_order=0)

void l1 (int * a, int x, int y, int n)
{
  int i;

  i = 0;
  goto <D.4471>;
  <D.4470>:
  _1 = x * y;
  _2 = (long unsigned int) i;
  _3 = _2 * 4;
  _4 = a + _3;
  _5 = i + _1;
  *_4 = _5;
  i = i + 1;
  <D.4471>:
  if (i < n) goto <D.4470>; else goto <D.4468>;
  <D.4468>:
  return;
}



;; Function l2 (l2, funcdef_no=1, decl_uid=4475, cgraph_uid=2, symbol_order=1)

int l2 (int * p, int * q, int n)
{
  int i;
  int s;
  int D.4557;

  s = 0;
  i = 0;
  goto <D.4482>;
  <D.4481>:
  _1 = p != q;
  _2 = (int) _1;
  _3 = i + _2;
  s = s + _3;
  i = i + 1;
  <D.4482>:
  if (i < n) goto <D.4481>; else goto <D.4479>;
  <D.4479>:
  D.4557 = s;
  goto <D.4558>;
  <D.4558>:
  return D.4557;
}



;; Function l3 (l3, funcdef_no=2, decl_uid=4485, cgraph_uid=3, symbol_order=2)

int l3 (int * p, int n)
{
  int i;
  int s;
  int D.4559;

  s = 0;
  i = 0;
  goto <D.4492>;
  <D.4491>:
  _1 = *p;
  _2 = i + _1;
  s = s + _2;
  i = i + 1;
  <D.4492>:
  if (i < n) goto <D.4491>; else goto <D.4489>;
  <D.4489>:
  D.4559 = s;
  goto <D.4560>;
  <D.4560>:
  return D.4559;
}



;; Function l4 (l4, funcdef_no=3, decl_uid=4497, cgraph_uid=4, symbol_order=3)

int l4 (int * c, int x, int y, int n)
{
  int i;
  int s;
  int D.4563;

  s = 0;
  i = 0;
  goto <D.4504>;
  <D.4503>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = c + _2;
  _4 = *_3;
  if (_4 != 0) goto <D.4561>; else goto <D.4562>;
  <D.4561>:
  _5 = x * y;
  s = s + _5;
  <D.4562>:
  i = i + 1;
  <D.4504>:
  if (i < n) goto <D.4503>; else goto <D.4501>;
  <D.4501>:
  D.4563 = s;
  goto <D.4564>;
  <D.4564>:
  return D.4563;
}



;; Function l5 (l5, funcdef_no=4, decl_uid=4509, cgraph_uid=5, symbol_order=4)

void l5 (int * a, int x, int y, int n)
{
  int i;

  i = 0;
  goto <D.4515>;
  <D.4514>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = a + _2;
  _4 = x / y;
  *_3 = _4;
  i = i + 1;
  <D.4515>:
  if (i < n) goto <D.4514>; else goto <D.4512>;
  <D.4512>:
  return;
}



;; Function l6 (l6, funcdef_no=5, decl_uid=4520, cgraph_uid=6, symbol_order=5)

int l6 (int * c, int x, int y, int n)
{
  int i;
  int s;
  int D.4567;

  s = 0;
  i = 0;
  goto <D.4527>;
  <D.4526>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = c + _2;
  _4 = *_3;
  if (_4 != 0) goto <D.4565>; else goto <D.4566>;
  <D.4565>:
  _5 = x / y;
  s = s + _5;
  <D.4566>:
  i = i + 1;
  <D.4527>:
  if (i < n) goto <D.4526>; else goto <D.4524>;
  <D.4524>:
  D.4567 = s;
  goto <D.4568>;
  <D.4568>:
  return D.4567;
}



;; Function l7 (l7, funcdef_no=6, decl_uid=4532, cgraph_uid=7, symbol_order=6)

void l7 (unsigned int * a, unsigned int b, int * q, int n)
{
  int i;

  i = 0;
  goto <D.4538>;
  <D.4537>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = a + _2;
  _4 = *_3;
  _5 = _4 >> b;
  _6 = _5 & 1;
  if (_6 != 0) goto <D.4569>; else goto <D.4570>;
  <D.4569>:
  _7 = (long unsigned int) i;
  _8 = _7 * 4;
  _9 = q + _8;
  *_9 = 0;
  <D.4570>:
  i = i + 1;
  <D.4538>:
  if (i < n) goto <D.4537>; else goto <D.4535>;
  <D.4535>:
  return;
}



;; Function l8 (l8, funcdef_no=7, decl_uid=4543, cgraph_uid=8, symbol_order=7)

void l8 (int * a, int x, int n, int m)
{
  int t;
  int j;
  int i;

  i = 0;
  goto <D.4555>;
  <D.4554>:
  j = 0;
  goto <D.4553>;
  <D.4552>:
  _1 = (long unsigned int) j;
  _2 = _1 * 4;
  _3 = a + _2;
  t = *_3;
  _4 = x * i;
  _5 = (long unsigned int) j;
  _6 = _5 * 4;
  _7 = a + _6;
  _8 = t + _4;
  *_7 = _8;
  j = j + 1;
  <D.4553>:
  if (j < m) goto <D.4552>; else goto <D.4550>;
  <D.4550>:
  i = i + 1;
  <D.4555>:
  if (i < n) goto <D.4554>; else goto <D.4548>;
  <D.4548>:
  return;
}


