
;; Function x1 (x1, funcdef_no=0, decl_uid=3606, cgraph_uid=1, symbol_order=0)

unsigned int x1 (int a, int b)
{
  int t;
  unsigned int u;
  unsigned int D.3636;

  a.0_1 = (unsigned int) a;
  b.1_2 = (unsigned int) b;
  u = a.0_1 * b.1_2;
  t = a * b;
  t.2_3 = (unsigned int) t;
  D.3636 = u + t.2_3;
  goto <D.3637>;
  <D.3637>:
  return D.3636;
}



;; Function x2 (x2, funcdef_no=1, decl_uid=3613, cgraph_uid=2, symbol_order=1)

void x2 (long unsigned int x, long unsigned int * p, int n)
{
  int i;

  i = 0;
  goto <D.3619>;
  <D.3618>:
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
  <D.3619>:
  if (i < n) goto <D.3618>; else goto <D.3616>;
  <D.3616>:
  return;
}



;; Function x3 (x3, funcdef_no=2, decl_uid=3622, cgraph_uid=3, symbol_order=2)

unsigned int x3 (unsigned int a, unsigned int b)
{
  unsigned int c;
  unsigned int D.3640;

  c = a;
  if (b != 0) goto <D.3638>; else goto <D.3639>;
  <D.3638>:
  c = a;
  <D.3639>:
  D.3640 = a + c;
  goto <D.3641>;
  <D.3641>:
  return D.3640;
}



;; Function x4 (x4, funcdef_no=3, decl_uid=3626, cgraph_uid=4, symbol_order=3)

int x4 (int * p)
{
  int c;
  int b;
  int D.3642;

  b = *p;
  c = *p;
  D.3642 = b + c;
  goto <D.3643>;
  <D.3643>:
  return D.3642;
}



;; Function x5 (x5, funcdef_no=4, decl_uid=3631, cgraph_uid=5, symbol_order=4)

double x5 (double * p)
{
  double c;
  double b;
  double D.3644;

  b = *p;
  c = *p;
  D.3644 = b + c;
  goto <D.3645>;
  <D.3645>:
  return D.3644;
}


