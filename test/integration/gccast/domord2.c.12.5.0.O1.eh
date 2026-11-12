
;; Function d4 (d4, funcdef_no=0, decl_uid=3608, cgraph_uid=1, symbol_order=0)

int d4 (int n, int m)
{
  int k;
  int j;
  int i;
  int * ps;
  int s;
  int D.3628;

  s = 0;
  ps = &s;
  i = 0;
  goto <D.3626>;
  <D.3625>:
  j = 0;
  goto <D.3620>;
  <D.3619>:
  _1 = *ps;
  _2 = j + _1;
  *ps = _2;
  j = j + 1;
  <D.3620>:
  if (j < m) goto <D.3619>; else goto <D.3617>;
  <D.3617>:
  k = 0;
  goto <D.3624>;
  <D.3623>:
  _3 = *ps;
  _4 = k + _3;
  *ps = _4;
  k = k + 1;
  <D.3624>:
  if (k < m) goto <D.3623>; else goto <D.3621>;
  <D.3621>:
  i = i + 1;
  <D.3626>:
  if (i < n) goto <D.3625>; else goto <D.3615>;
  <D.3615>:
  D.3628 = s;
  goto <D.3630>;
  <D.3630>:
  s = {CLOBBER(eol)};
  goto <D.3629>;
  <D.3629>:
  return D.3628;
}


