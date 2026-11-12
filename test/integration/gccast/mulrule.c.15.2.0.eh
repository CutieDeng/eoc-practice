
;; Function r1 (r1, funcdef_no=0, decl_uid=4464, cgraph_uid=1, symbol_order=0)

unsigned int r1 (unsigned int a, unsigned int b, unsigned int c)
{
  unsigned int u;
  unsigned int v;
  unsigned int t;
  unsigned int D.4506;

  t = -a;
  v = -b;
  u = t * v;
  D.4506 = u * c;
  goto <D.4507>;
  <D.4507>:
  return D.4506;
}



;; Function r2 (r2, funcdef_no=1, decl_uid=4471, cgraph_uid=2, symbol_order=1)

unsigned int r2 (unsigned int a, unsigned int b)
{
  unsigned int u;
  unsigned int t;
  unsigned int D.4508;

  t = -a;
  u = t * 5;
  D.4508 = u * b;
  goto <D.4509>;
  <D.4509>:
  return D.4508;
}



;; Function r3 (r3, funcdef_no=2, decl_uid=4478, cgraph_uid=3, symbol_order=2)

unsigned int r3 (unsigned int a, unsigned int b, unsigned int c)
{
  unsigned int w;
  unsigned int u;
  unsigned int t;
  unsigned int D.4510;

  t = -a;
  u = t * b;
  w = c * 7;
  D.4510 = u * w;
  goto <D.4511>;
  <D.4511>:
  return D.4510;
}



;; Function r4 (r4, funcdef_no=3, decl_uid=4485, cgraph_uid=4, symbol_order=3)

int r4 (int a, int b)
{
  int t;
  int D.4512;

  t = -a;
  D.4512 = t + b;
  goto <D.4513>;
  <D.4513>:
  return D.4512;
}



;; Function r5 (r5, funcdef_no=4, decl_uid=4491, cgraph_uid=5, symbol_order=4)

unsigned int r5 (unsigned int a, unsigned int b, unsigned int c)
{
  unsigned int d;
  unsigned int t;
  unsigned int D.4514;

  t = -a;
  d = b - c;
  D.4514 = t * d;
  goto <D.4515>;
  <D.4515>:
  return D.4514;
}



;; Function r6 (r6, funcdef_no=5, decl_uid=4497, cgraph_uid=6, symbol_order=5)

int r6 (int a, int b)
{
  int t;
  int D.4516;

  t = -a;
  _1 = t * 3;
  D.4516 = b + _1;
  goto <D.4517>;
  <D.4517>:
  return D.4516;
}



;; Function r7 (r7, funcdef_no=6, decl_uid=4502, cgraph_uid=7, symbol_order=6)

int r7 (int a, int b)
{
  int c;
  int D.4520;

  c = -1;
  if (b != 0) goto <D.4518>; else goto <D.4519>;
  <D.4518>:
  c = -1;
  <D.4519>:
  _1 = a * c;
  D.4520 = b + _1;
  goto <D.4521>;
  <D.4521>:
  return D.4520;
}


