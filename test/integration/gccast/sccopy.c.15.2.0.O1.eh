
;; Function s1 (s1, funcdef_no=0, decl_uid=4464, cgraph_uid=1, symbol_order=0)

int s1 (int n)
{
  int i;
  int * ps;
  int s;
  int D.4500;

  s = 0;
  ps = &s;
  i = 0;
  goto <D.4472>;
  <D.4471>:
  _1 = *ps;
  _2 = i + _1;
  *ps = _2;
  i = i + 1;
  <D.4472>:
  if (i < n) goto <D.4471>; else goto <D.4469>;
  <D.4469>:
  D.4500 = s;
  goto <D.4502>;
  <D.4502>:
  s = {CLOBBER(eos)};
  goto <D.4501>;
  <D.4501>:
  return D.4500;
}



;; Function s4 (s4, funcdef_no=1, decl_uid=4475, cgraph_uid=2, symbol_order=1)

int s4 (int n, int m)
{
  int j;
  int i;
  int * ps;
  int s;
  int D.4503;

  s = 0;
  ps = &s;
  i = 0;
  goto <D.4488>;
  <D.4487>:
  j = i + 1;
  goto <D.4486>;
  <D.4485>:
  _1 = *ps;
  _2 = j + _1;
  *ps = _2;
  j = j + 1;
  <D.4486>:
  if (j < m) goto <D.4485>; else goto <D.4483>;
  <D.4483>:
  i = i + 1;
  <D.4488>:
  if (i < n) goto <D.4487>; else goto <D.4481>;
  <D.4481>:
  D.4503 = s;
  goto <D.4505>;
  <D.4505>:
  s = {CLOBBER(eos)};
  goto <D.4504>;
  <D.4504>:
  return D.4503;
}



;; Function s6 (s6, funcdef_no=2, decl_uid=4490, cgraph_uid=3, symbol_order=2)

int s6 (int n)
{
  int i;
  int * ps;
  int s;
  int D.4506;

  s = 0;
  ps = &s;
  i = 0;
  goto <D.4498>;
  <D.4497>:
  _1 = *ps;
  _2 = i + _1;
  *ps = _2;
  g (i);
  i = i + 1;
  <D.4498>:
  if (i < n) goto <D.4497>; else goto <D.4495>;
  <D.4495>:
  D.4506 = s;
  goto <D.4508>;
  <D.4508>:
  s = {CLOBBER(eos)};
  goto <D.4507>;
  <D.4507>:
  return D.4506;
}


