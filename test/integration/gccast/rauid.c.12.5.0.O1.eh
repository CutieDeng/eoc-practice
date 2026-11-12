
;; Function u1 (u1, funcdef_no=0, decl_uid=3608, cgraph_uid=1, symbol_order=0)

unsigned int u1 (unsigned int * p, unsigned int a, unsigned int b, unsigned int c)
{
  unsigned int x;
  unsigned int t;
  unsigned int D.3662;

  _1 = a * 3;
  _2 = b * 5;
  t = _1 + _2;
  _3 = c * 7;
  t = t + _3;
  x = *p;
  D.3662 = t + x;
  goto <D.3663>;
  <D.3663>:
  return D.3662;
}



;; Function u12 (u12, funcdef_no=1, decl_uid=3616, cgraph_uid=2, symbol_order=1)

unsigned int u12 (unsigned int c, unsigned int b, unsigned int a, unsigned int * p)
{
  unsigned int x;
  unsigned int t;
  unsigned int D.3664;

  _1 = a * 3;
  _2 = b * 5;
  t = _1 + _2;
  _3 = c * 7;
  t = t + _3;
  x = *p;
  D.3664 = t + x;
  goto <D.3665>;
  <D.3665>:
  return D.3664;
}



;; Function u13 (u13, funcdef_no=2, decl_uid=3624, cgraph_uid=3, symbol_order=2)

unsigned int u13 (unsigned int * p, unsigned int a, unsigned int b, unsigned int c)
{
  unsigned int y;
  unsigned int x;
  unsigned int t;
  unsigned int D.3666;

  _1 = a * 3;
  _2 = b * 5;
  t = _1 + _2;
  x = *p;
  t = t + x;
  y = MEM[(unsigned int *)p + 4B];
  _3 = t + y;
  D.3666 = c + _3;
  goto <D.3667>;
  <D.3667>:
  return D.3666;
}



;; Function u24 (u24, funcdef_no=3, decl_uid=3633, cgraph_uid=4, symbol_order=3)

unsigned int u24 (unsigned int c, unsigned int b, unsigned int a, unsigned int * p)
{
  unsigned int y;
  unsigned int x;
  unsigned int t;
  unsigned int D.3668;

  _1 = a * 3;
  _2 = b * 5;
  t = _1 + _2;
  x = *p;
  t = t + x;
  y = MEM[(unsigned int *)p + 4B];
  _3 = t + y;
  D.3668 = c + _3;
  goto <D.3669>;
  <D.3669>:
  return D.3668;
}



;; Function u25 (u25, funcdef_no=4, decl_uid=3642, cgraph_uid=5, symbol_order=4)

unsigned int u25 (unsigned int * p, unsigned int a, unsigned int b, unsigned int c)
{
  unsigned int y;
  unsigned int x;
  unsigned int t;
  unsigned int D.3670;

  t = a + b;
  t = t + c;
  _1 = p + 4;
  _2 = *_1;
  x = _2 * 9;
  t = t + x;
  y = MEM[(unsigned int *)p + 8B];
  D.3670 = t + y;
  goto <D.3671>;
  <D.3671>:
  return D.3670;
}



;; Function u36 (u36, funcdef_no=5, decl_uid=3651, cgraph_uid=6, symbol_order=5)

unsigned int u36 (unsigned int c, unsigned int b, unsigned int a, unsigned int * p)
{
  unsigned int y;
  unsigned int x;
  unsigned int t;
  unsigned int D.3672;

  t = a + b;
  t = t + c;
  _1 = p + 4;
  _2 = *_1;
  x = _2 * 9;
  t = t + x;
  y = MEM[(unsigned int *)p + 8B];
  D.3672 = t + y;
  goto <D.3673>;
  <D.3673>:
  return D.3672;
}



;; Function u40 (u40, funcdef_no=6, decl_uid=3658, cgraph_uid=7, symbol_order=6)

unsigned int u40 (unsigned int a, unsigned int b)
{
  unsigned int t;
  unsigned int D.3674;

  t = a + 5;
  D.3674 = t * b;
  goto <D.3675>;
  <D.3675>:
  return D.3674;
}


