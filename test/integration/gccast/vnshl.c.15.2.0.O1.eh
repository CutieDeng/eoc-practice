
;; Function l1 (l1, funcdef_no=0, decl_uid=4463, cgraph_uid=1, symbol_order=0)

void l1 (unsigned int x, unsigned int * p)
{
  unsigned int b;
  unsigned int a;

  a = x * 4;
  b = x << 2;
  *p = a;
  _1 = p + 4;
  *_1 = b;
  return;
}



;; Function l2 (l2, funcdef_no=1, decl_uid=4469, cgraph_uid=2, symbol_order=1)

void l2 (unsigned int x, unsigned int * p)
{
  unsigned int a;
  unsigned int b;

  b = x << 2;
  a = x * 4;
  *p = b;
  _1 = p + 4;
  *_1 = a;
  return;
}



;; Function l3 (l3, funcdef_no=2, decl_uid=4475, cgraph_uid=3, symbol_order=2)

unsigned int l3 (unsigned int x, unsigned int y)
{
  unsigned int u;
  unsigned int t;
  unsigned int D.4497;

  t = x << 3;
  u = t + y;
  D.4497 = u * y;
  goto <D.4498>;
  <D.4498>:
  return D.4497;
}



;; Function l4 (l4, funcdef_no=3, decl_uid=4481, cgraph_uid=4, symbol_order=3)

void l4 (int x, int * p)
{
  int b;
  int a;

  a = x * 4;
  b = x << 2;
  *p = a;
  _1 = p + 4;
  *_1 = b;
  return;
}



;; Function l5 (l5, funcdef_no=4, decl_uid=4489, cgraph_uid=5, symbol_order=4)

void l5 (long unsigned int x, long unsigned int * p, long unsigned int * q, int n)
{
  int i;

  i = 0;
  goto <D.4495>;
  <D.4494>:
  _1 = (long unsigned int) i;
  _2 = _1 * 8;
  _3 = p + _2;
  _4 = x << 5;
  *_3 = _4;
  _5 = (long unsigned int) i;
  _6 = _5 * 8;
  _7 = q + _6;
  _8 = x * 32;
  *_7 = _8;
  i = i + 1;
  <D.4495>:
  if (i < n) goto <D.4494>; else goto <D.4492>;
  <D.4492>:
  return;
}


