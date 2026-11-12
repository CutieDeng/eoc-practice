
;; Function m1 (m1, funcdef_no=0, decl_uid=3606, cgraph_uid=1, symbol_order=0)

unsigned int m1 (unsigned int a, unsigned int b)
{
  unsigned int t;
  unsigned int D.3645;

  t = -a;
  D.3645 = t * b;
  goto <D.3646>;
  <D.3646>:
  return D.3645;
}



;; Function m2 (m2, funcdef_no=1, decl_uid=3612, cgraph_uid=2, symbol_order=1)

unsigned int m2 (unsigned int a, unsigned int b, unsigned int c)
{
  unsigned int u;
  unsigned int t;
  unsigned int D.3647;

  t = -a;
  u = t * b;
  D.3647 = u * c;
  goto <D.3648>;
  <D.3648>:
  return D.3647;
}



;; Function m3 (m3, funcdef_no=2, decl_uid=3619, cgraph_uid=3, symbol_order=2)

unsigned int m3 (unsigned int a, unsigned int b, unsigned int c)
{
  unsigned int v;
  unsigned int u;
  unsigned int t;
  unsigned int D.3649;

  t = -a;
  u = t * c;
  v = -b;
  D.3649 = u * v;
  goto <D.3650>;
  <D.3650>:
  return D.3649;
}



;; Function m5 (m5, funcdef_no=3, decl_uid=3628, cgraph_uid=4, symbol_order=3)

unsigned int m5 (unsigned int a, unsigned int b, unsigned int c, unsigned int d)
{
  unsigned int u;
  unsigned int t;
  unsigned int D.3651;

  t = -c;
  u = a * b;
  u = u * t;
  D.3651 = u * d;
  goto <D.3652>;
  <D.3652>:
  return D.3651;
}



;; Function m6 (m6, funcdef_no=4, decl_uid=3635, cgraph_uid=5, symbol_order=4)

unsigned int m6 (unsigned int * p, unsigned int b, int n)
{
  unsigned int t;
  int i;
  unsigned int s;
  unsigned int D.3653;

  s = 1;
  i = 0;
  goto <D.3643>;
  <D.3642>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = p + _2;
  _4 = *_3;
  t = -_4;
  _5 = s * t;
  s = b * _5;
  i = i + 1;
  <D.3643>:
  if (i < n) goto <D.3642>; else goto <D.3640>;
  <D.3640>:
  D.3653 = s;
  goto <D.3654>;
  <D.3654>:
  return D.3653;
}


