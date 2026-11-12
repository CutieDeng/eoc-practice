
;; Function m1 (m1, funcdef_no=0, decl_uid=4463, cgraph_uid=1, symbol_order=0)

unsigned int m1 (unsigned int a, unsigned int b)
{
  unsigned int t;
  unsigned int D.4502;

  t = -a;
  D.4502 = t * b;
  goto <D.4503>;
  <D.4503>:
  return D.4502;
}



;; Function m2 (m2, funcdef_no=1, decl_uid=4469, cgraph_uid=2, symbol_order=1)

unsigned int m2 (unsigned int a, unsigned int b, unsigned int c)
{
  unsigned int u;
  unsigned int t;
  unsigned int D.4504;

  t = -a;
  u = t * b;
  D.4504 = u * c;
  goto <D.4505>;
  <D.4505>:
  return D.4504;
}



;; Function m3 (m3, funcdef_no=2, decl_uid=4476, cgraph_uid=3, symbol_order=2)

unsigned int m3 (unsigned int a, unsigned int b, unsigned int c)
{
  unsigned int v;
  unsigned int u;
  unsigned int t;
  unsigned int D.4506;

  t = -a;
  u = t * c;
  v = -b;
  D.4506 = u * v;
  goto <D.4507>;
  <D.4507>:
  return D.4506;
}



;; Function m5 (m5, funcdef_no=3, decl_uid=4485, cgraph_uid=4, symbol_order=3)

unsigned int m5 (unsigned int a, unsigned int b, unsigned int c, unsigned int d)
{
  unsigned int u;
  unsigned int t;
  unsigned int D.4508;

  t = -c;
  u = a * b;
  u = u * t;
  D.4508 = u * d;
  goto <D.4509>;
  <D.4509>:
  return D.4508;
}



;; Function m6 (m6, funcdef_no=4, decl_uid=4492, cgraph_uid=5, symbol_order=4)

unsigned int m6 (unsigned int * p, unsigned int b, int n)
{
  unsigned int t;
  int i;
  unsigned int s;
  unsigned int D.4510;

  s = 1;
  i = 0;
  goto <D.4500>;
  <D.4499>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = p + _2;
  _4 = *_3;
  t = -_4;
  _5 = s * t;
  s = b * _5;
  i = i + 1;
  <D.4500>:
  if (i < n) goto <D.4499>; else goto <D.4497>;
  <D.4497>:
  D.4510 = s;
  goto <D.4511>;
  <D.4511>:
  return D.4510;
}


