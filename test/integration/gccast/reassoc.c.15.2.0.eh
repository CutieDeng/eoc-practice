
;; Function r1 (r1, funcdef_no=0, decl_uid=4463, cgraph_uid=1, symbol_order=0)

long unsigned int r1 (int * p, int n)
{
  int i;
  int x;
  long unsigned int t;
  long unsigned int D.4495;

  t = 0;
  x = *p;
  i = 0;
  goto <D.4471>;
  <D.4470>:
  _1 = (long unsigned int) i;
  p.0_2 = (long unsigned int) p;
  _3 = _1 + p.0_2;
  t = t + _3;
  i = i + 1;
  <D.4471>:
  if (i < n) goto <D.4470>; else goto <D.4468>;
  <D.4468>:
  _4 = (long unsigned int) x;
  D.4495 = t + _4;
  goto <D.4496>;
  <D.4496>:
  return D.4495;
}



;; Function r2 (r2, funcdef_no=1, decl_uid=4475, cgraph_uid=2, symbol_order=1)

unsigned int r2 (unsigned int * a, unsigned int k, int n)
{
  int i;
  unsigned int t;
  unsigned int D.4497;

  t = 0;
  i = 0;
  goto <D.4482>;
  <D.4481>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = a + _2;
  _4 = *_3;
  _5 = k + _4;
  t = t + _5;
  i = i + 1;
  <D.4482>:
  if (i < n) goto <D.4481>; else goto <D.4479>;
  <D.4479>:
  D.4497 = t;
  goto <D.4498>;
  <D.4498>:
  return D.4497;
}



;; Function r3 (r3, funcdef_no=2, decl_uid=4486, cgraph_uid=3, symbol_order=2)

unsigned int r3 (unsigned int * a, unsigned int * b, int n)
{
  int i;
  unsigned int t;
  unsigned int D.4499;

  t = 1;
  i = 0;
  goto <D.4493>;
  <D.4492>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = a + _2;
  _4 = *_3;
  _5 = t + _4;
  _6 = (long unsigned int) i;
  _7 = _6 * 4;
  _8 = b + _7;
  _9 = *_8;
  t = _5 + _9;
  i = i + 1;
  <D.4493>:
  if (i < n) goto <D.4492>; else goto <D.4490>;
  <D.4490>:
  D.4499 = t;
  goto <D.4500>;
  <D.4500>:
  return D.4499;
}


