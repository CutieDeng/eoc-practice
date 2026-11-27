
;; Function show (show, funcdef_no=0, decl_uid=4465, cgraph_uid=1, symbol_order=0)

__attribute__((noinline))
void show (int * p, int n)
{
  int i;

  i = 0;
  goto <D.4471>;
  <D.4470>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = p + _2;
  _4 = *_3;
  sink (_4);
  i = i + 1;
  <D.4471>:
  if (i < n) goto <D.4470>; else goto <D.4468>;
  <D.4468>:
  return;
}



;; Function run (run, funcdef_no=1, decl_uid=4474, cgraph_uid=2, symbol_order=1)

int run (int * p, int n)
{
  int k;
  int D.4486;

  k = 0;
  goto <D.4478>;
  <D.4479>:
  k = k + 1;
  n = n + -1;
  <D.4478>:
  if (n > 0) goto <D.4485>; else goto <D.4477>;
  <D.4485>:
  _1 = sink (k);
  if (_1 != 0) goto <D.4479>; else goto <D.4477>;
  <D.4477>:
  show (p, k);
  D.4486 = k;
  goto <D.4487>;
  <D.4487>:
  return D.4486;
}



;; Function low (low, funcdef_no=2, decl_uid=4482, cgraph_uid=3, symbol_order=2)

int low (int * p, int n)
{
  int D.4488;

  _1 = n & 255;
  show (p, _1);
  D.4488 = n;
  goto <D.4489>;
  <D.4489>:
  return D.4488;
}


