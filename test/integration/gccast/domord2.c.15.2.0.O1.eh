
;; Function d4 (d4, funcdef_no=0, decl_uid=4465, cgraph_uid=1, symbol_order=0)

int d4 (int n, int m)
{
  int k;
  int j;
  int i;
  int * ps;
  int s;
  int D.4485;

  s = 0;
  ps = &s;
  i = 0;
  goto <D.4483>;
  <D.4482>:
  j = 0;
  goto <D.4477>;
  <D.4476>:
  _1 = *ps;
  _2 = j + _1;
  *ps = _2;
  j = j + 1;
  <D.4477>:
  if (j < m) goto <D.4476>; else goto <D.4474>;
  <D.4474>:
  k = 0;
  goto <D.4481>;
  <D.4480>:
  _3 = *ps;
  _4 = k + _3;
  *ps = _4;
  k = k + 1;
  <D.4481>:
  if (k < m) goto <D.4480>; else goto <D.4478>;
  <D.4478>:
  i = i + 1;
  <D.4483>:
  if (i < n) goto <D.4482>; else goto <D.4472>;
  <D.4472>:
  D.4485 = s;
  goto <D.4487>;
  <D.4487>:
  s = {CLOBBER(eos)};
  goto <D.4486>;
  <D.4486>:
  return D.4485;
}


