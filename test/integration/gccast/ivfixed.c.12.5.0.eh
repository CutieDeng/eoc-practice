
;; Function sum_g (sum_g, funcdef_no=0, decl_uid=3608, cgraph_uid=1, symbol_order=2)

long int sum_g (int n)
{
  int i;
  long int t;
  long int D.3637;

  t = 0;
  i = 0;
  goto <D.3615>;
  <D.3614>:
  _1 = g[i];
  _2 = (long int) _1;
  t = t + _2;
  i = i + 1;
  <D.3615>:
  if (i < n) goto <D.3614>; else goto <D.3612>;
  <D.3612>:
  D.3637 = t;
  goto <D.3638>;
  <D.3638>:
  return D.3637;
}



;; Function fill_s (fill_s, funcdef_no=1, decl_uid=3617, cgraph_uid=2, symbol_order=3)

void fill_s (int n)
{
  int i;

  i = 0;
  goto <D.3623>;
  <D.3622>:
  _1 = i + 2;
  s[_1] = i;
  i = i + 1;
  <D.3623>:
  if (i < n) goto <D.3622>; else goto <D.3620>;
  <D.3620>:
  return;
}



;; Function pairs_e (pairs_e, funcdef_no=2, decl_uid=3625, cgraph_uid=3, symbol_order=4)

long int pairs_e (int n)
{
  int i;
  long int t;
  long int D.3639;

  t = 0;
  i = 1;
  goto <D.3632>;
  <D.3631>:
  _1 = e[i];
  _2 = i + -1;
  _3 = e[_2];
  _4 = _1 + _3;
  _5 = (long int) _4;
  t = t + _5;
  i = i + 1;
  <D.3632>:
  if (i < n) goto <D.3631>; else goto <D.3629>;
  <D.3629>:
  D.3639 = t;
  goto <D.3640>;
  <D.3640>:
  return D.3639;
}



;; Function get_s (get_s, funcdef_no=3, decl_uid=3634, cgraph_uid=4, symbol_order=5)

int get_s (int k)
{
  int D.3641;

  D.3641 = s[k];
  goto <D.3642>;
  <D.3642>:
  return D.3641;
}


