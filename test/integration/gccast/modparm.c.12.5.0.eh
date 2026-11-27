
;; Function show (show, funcdef_no=0, decl_uid=3608, cgraph_uid=1, symbol_order=0)

__attribute__((noinline))
void show (int * p, int n)
{
  int i;

  i = 0;
  goto <D.3614>;
  <D.3613>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = p + _2;
  _4 = *_3;
  sink (_4);
  i = i + 1;
  <D.3614>:
  if (i < n) goto <D.3613>; else goto <D.3611>;
  <D.3611>:
  return;
}



;; Function run (run, funcdef_no=1, decl_uid=3617, cgraph_uid=2, symbol_order=1)

int run (int * p, int n)
{
  int k;
  int D.3629;

  k = 0;
  goto <D.3621>;
  <D.3622>:
  k = k + 1;
  n = n + -1;
  <D.3621>:
  if (n > 0) goto <D.3628>; else goto <D.3620>;
  <D.3628>:
  _1 = sink (k);
  if (_1 != 0) goto <D.3622>; else goto <D.3620>;
  <D.3620>:
  show (p, k);
  D.3629 = k;
  goto <D.3630>;
  <D.3630>:
  return D.3629;
}



;; Function low (low, funcdef_no=2, decl_uid=3625, cgraph_uid=3, symbol_order=2)

int low (int * p, int n)
{
  int D.3631;

  _1 = n & 255;
  show (p, _1);
  D.3631 = n;
  goto <D.3632>;
  <D.3632>:
  return D.3631;
}


