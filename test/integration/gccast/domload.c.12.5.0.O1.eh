
;; Function f_load (f_load, funcdef_no=1, decl_uid=3622, cgraph_uid=2, symbol_order=1)

int f_load (int k)
{
  void * y;
  int r;
  void * x;
  void * c;
  int D.3646;

  c = 0B;
  use (&c);
  x = c;
  counter = k;
  r = find (k);
  if (r < 0) goto <D.3644>; else goto <D.3645>;
  <D.3644>:
  D.3646 = -1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3648>;
  <D.3645>:
  y = c;
  _1 = sink (x, r);
  _2 = sink (y, r);
  D.3646 = _1 + _2;
  goto <D.3648>;
  <D.3648>:
  c = {CLOBBER(eol)};
  goto <D.3647>;
  <D.3647>:
  return D.3646;
}



;; Function find (find, funcdef_no=0, decl_uid=3614, cgraph_uid=1, symbol_order=0)

int find (int k)
{
  int i;
  int D.3651;

  i = 0;
  goto <D.3620>;
  <D.3619>:
  _1 = tab[i];
  if (k == _1) goto <D.3649>; else goto <D.3650>;
  <D.3649>:
  D.3651 = i;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3652>;
  <D.3650>:
  i = i + 1;
  <D.3620>:
  if (i <= 5) goto <D.3619>; else goto <D.3617>;
  <D.3617>:
  report (k);
  D.3651 = -1;
  goto <D.3652>;
  <D.3652>:
  return D.3651;
}



;; Function f_load2 (f_load2, funcdef_no=3, decl_uid=3637, cgraph_uid=4, symbol_order=3)

int f_load2 (int k)
{
  void * y;
  int r;
  void * x;
  void * c;
  int D.3655;

  c = 0B;
  use (&c);
  x = c;
  r = find2 (k);
  if (r < 0) goto <D.3653>; else goto <D.3654>;
  <D.3653>:
  D.3655 = -1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3657>;
  <D.3654>:
  y = c;
  _1 = sink (x, r);
  _2 = sink (y, r);
  D.3655 = _1 + _2;
  goto <D.3657>;
  <D.3657>:
  c = {CLOBBER(eol)};
  goto <D.3656>;
  <D.3656>:
  return D.3655;
}



;; Function find2 (find2, funcdef_no=2, decl_uid=3629, cgraph_uid=3, symbol_order=2)

int find2 (int k)
{
  int i;
  int D.3660;

  i = 0;
  goto <D.3635>;
  <D.3634>:
  _1 = tab[i];
  if (k == _1) goto <D.3658>; else goto <D.3659>;
  <D.3658>:
  D.3660 = i;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3661>;
  <D.3659>:
  i = i + 1;
  <D.3635>:
  if (i <= 5) goto <D.3634>; else goto <D.3632>;
  <D.3632>:
  report (k);
  D.3660 = -1;
  goto <D.3661>;
  <D.3661>:
  return D.3660;
}


