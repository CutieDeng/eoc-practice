
;; Function nn_pre (nn_pre, funcdef_no=0, decl_uid=4463, cgraph_uid=1, symbol_order=0)

int nn_pre (int * p, int n)
{
  int i;
  int s;
  int D.4495;

  s = *p;
  i = 0;
  goto <D.4470>;
  <D.4469>:
  if (p != 0B) goto <D.4493>; else goto <D.4494>;
  <D.4493>:
  s = s + i;
  <D.4494>:
  i = i + 1;
  <D.4470>:
  if (i < n) goto <D.4469>; else goto <D.4467>;
  <D.4467>:
  D.4495 = s;
  goto <D.4496>;
  <D.4496>:
  return D.4495;
}



;; Function nn_cast (nn_cast, funcdef_no=1, decl_uid=4473, cgraph_uid=2, symbol_order=1)

long unsigned int nn_cast (int * p, int n)
{
  long unsigned int u;
  int x;
  long unsigned int D.4497;

  x = *p;
  u = (long unsigned int) p;
  _1 = (long unsigned int) x;
  _2 = u + _1;
  _3 = (long unsigned int) n;
  D.4497 = _2 + _3;
  goto <D.4498>;
  <D.4498>:
  return D.4497;
}



;; Function nn_store (nn_store, funcdef_no=2, decl_uid=4479, cgraph_uid=3, symbol_order=2)

int nn_store (int * p, int v)
{
  int D.4499;

  *p = v;
  _1 = p == 0B;
  D.4499 = (int) _1;
  goto <D.4500>;
  <D.4500>:
  return D.4499;
}



;; Function nn_loop (nn_loop, funcdef_no=3, decl_uid=4483, cgraph_uid=4, symbol_order=3)

int nn_loop (int * * pp, int n)
{
  int * p;
  int i;
  int s;
  int D.4503;

  s = 0;
  i = 0;
  goto <D.4491>;
  <D.4490>:
  _1 = (long unsigned int) i;
  _2 = _1 * 8;
  _3 = pp + _2;
  p = *_3;
  _4 = *p;
  s = s + _4;
  if (p != 0B) goto <D.4501>; else goto <D.4502>;
  <D.4501>:
  s = s + 1;
  <D.4502>:
  i = i + 1;
  <D.4491>:
  if (i < n) goto <D.4490>; else goto <D.4488>;
  <D.4488>:
  D.4503 = s;
  goto <D.4504>;
  <D.4504>:
  return D.4503;
}


