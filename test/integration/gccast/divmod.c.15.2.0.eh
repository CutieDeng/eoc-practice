
;; Function dm1 (dm1, funcdef_no=0, decl_uid=4466, cgraph_uid=1, symbol_order=0)

int dm1 (int n, int m, int a, int b, int * q)
{
  int j;
  int i;
  int s;
  int D.4494;

  s = 0;
  i = 0;
  goto <D.4477>;
  <D.4476>:
  j = 0;
  <D.4475>:
  _1 = (long unsigned int) j;
  _2 = _1 * 4;
  _3 = q + _2;
  _4 = *_3;
  _5 = s + _4;
  _6 = a / b;
  s = _5 + _6;
  j = j + 1;
  if (j < m) goto <D.4475>; else goto <D.4473>;
  <D.4473>:
  _7 = a % b;
  s = s + _7;
  i = i + 1;
  <D.4477>:
  if (i < n) goto <D.4476>; else goto <D.4471>;
  <D.4471>:
  D.4494 = s;
  goto <D.4495>;
  <D.4495>:
  return D.4494;
}



;; Function dm2 (dm2, funcdef_no=1, decl_uid=4479, cgraph_uid=2, symbol_order=1)

int dm2 (int x)
{
  int y;
  int D.4496;

  y = x << 3;
  D.4496 = y % 8;
  goto <D.4497>;
  <D.4497>:
  return D.4496;
}



;; Function dm3 (dm3, funcdef_no=2, decl_uid=4483, cgraph_uid=3, symbol_order=2)

int dm3 (unsigned int u)
{
  int y;
  int D.4498;

  _1 = u >> 1;
  _2 = (int) _1;
  y = _2 & -8;
  _3 = y / 4;
  D.4498 = _3 & 1;
  goto <D.4499>;
  <D.4499>:
  return D.4498;
}



;; Function dm4 (dm4, funcdef_no=3, decl_uid=4488, cgraph_uid=4, symbol_order=3)

long int dm4 (int * a, int * b)
{
  long int d;
  int * q;
  int * p;
  long int D.4500;

  a.0_1 = (long unsigned int) a;
  _2 = a.0_1 & 18446744073709551600;
  p = (int *) _2;
  b.1_3 = (long unsigned int) b;
  _4 = b.1_3 & 18446744073709551600;
  q = (int *) _4;
  _5 = q - p;
  d = _5 /[ex] 4;
  D.4500 = d & 3;
  goto <D.4501>;
  <D.4501>:
  return D.4500;
}


