
;; Function x1 (x1, funcdef_no=0, decl_uid=4463, cgraph_uid=1, symbol_order=0)

unsigned int x1 (int a, int b)
{
  int t;
  unsigned int u;
  unsigned int D.4493;

  a.0_1 = (unsigned int) a;
  b.1_2 = (unsigned int) b;
  u = a.0_1 * b.1_2;
  t = a * b;
  t.2_3 = (unsigned int) t;
  D.4493 = u + t.2_3;
  goto <D.4494>;
  <D.4494>:
  return D.4493;
}



;; Function x2 (x2, funcdef_no=1, decl_uid=4470, cgraph_uid=2, symbol_order=1)

void x2 (long unsigned int x, long unsigned int * p, int n)
{
  int i;

  i = 0;
  goto <D.4476>;
  <D.4475>:
  _1 = x << 5;
  _2 = x * 32;
  _3 = _1 + _2;
  _4 = (long unsigned int) i;
  _5 = (long unsigned int) i;
  _6 = _5 * 8;
  _7 = p + _6;
  _8 = _3 + _4;
  *_7 = _8;
  i = i + 1;
  <D.4476>:
  if (i < n) goto <D.4475>; else goto <D.4473>;
  <D.4473>:
  return;
}



;; Function x3 (x3, funcdef_no=2, decl_uid=4479, cgraph_uid=3, symbol_order=2)

unsigned int x3 (unsigned int a, unsigned int b)
{
  unsigned int c;
  unsigned int D.4497;

  c = a;
  if (b != 0) goto <D.4495>; else goto <D.4496>;
  <D.4495>:
  c = a;
  <D.4496>:
  D.4497 = a + c;
  goto <D.4498>;
  <D.4498>:
  return D.4497;
}



;; Function x4 (x4, funcdef_no=3, decl_uid=4483, cgraph_uid=4, symbol_order=3)

int x4 (int * p)
{
  int c;
  int b;
  int D.4499;

  b = *p;
  c = *p;
  D.4499 = b + c;
  goto <D.4500>;
  <D.4500>:
  return D.4499;
}



;; Function x5 (x5, funcdef_no=4, decl_uid=4488, cgraph_uid=5, symbol_order=4)

double x5 (double * p)
{
  double c;
  double b;
  double D.4501;

  b = *p;
  c = *p;
  D.4501 = b + c;
  goto <D.4502>;
  <D.4502>:
  return D.4501;
}


