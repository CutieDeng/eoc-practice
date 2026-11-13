
;; Function dm1 (dm1, funcdef_no=0, decl_uid=3609, cgraph_uid=1, symbol_order=0)

int dm1 (int n, int m, int a, int b, int * q)
{
  int j;
  int i;
  int s;
  int D.3637;

  s = 0;
  i = 0;
  goto <D.3620>;
  <D.3619>:
  j = 0;
  <D.3618>:
  _1 = (long unsigned int) j;
  _2 = _1 * 4;
  _3 = q + _2;
  _4 = *_3;
  _5 = s + _4;
  _6 = a / b;
  s = _5 + _6;
  j = j + 1;
  if (j < m) goto <D.3618>; else goto <D.3616>;
  <D.3616>:
  _7 = a % b;
  s = s + _7;
  i = i + 1;
  <D.3620>:
  if (i < n) goto <D.3619>; else goto <D.3614>;
  <D.3614>:
  D.3637 = s;
  goto <D.3638>;
  <D.3638>:
  return D.3637;
}



;; Function dm2 (dm2, funcdef_no=1, decl_uid=3622, cgraph_uid=2, symbol_order=1)

int dm2 (int x)
{
  int y;
  int D.3639;

  y = x << 3;
  D.3639 = y % 8;
  goto <D.3640>;
  <D.3640>:
  return D.3639;
}



;; Function dm3 (dm3, funcdef_no=2, decl_uid=3626, cgraph_uid=3, symbol_order=2)

int dm3 (unsigned int u)
{
  int y;
  int D.3641;

  _1 = u >> 1;
  _2 = (int) _1;
  y = _2 & -8;
  _3 = y / 4;
  D.3641 = _3 & 1;
  goto <D.3642>;
  <D.3642>:
  return D.3641;
}



;; Function dm4 (dm4, funcdef_no=3, decl_uid=3631, cgraph_uid=4, symbol_order=3)

long int dm4 (int * a, int * b)
{
  long int d;
  int * q;
  int * p;
  long int D.3643;

  a.0_1 = (long unsigned int) a;
  _2 = a.0_1 & 18446744073709551600;
  p = (int *) _2;
  b.1_3 = (long unsigned int) b;
  _4 = b.1_3 & 18446744073709551600;
  q = (int *) _4;
  _5 = q - p;
  d = _5 /[ex] 4;
  D.3643 = d & 3;
  goto <D.3644>;
  <D.3644>:
  return D.3643;
}


