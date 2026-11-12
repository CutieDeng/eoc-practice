
;; Function d1 (d1, funcdef_no=0, decl_uid=3608, cgraph_uid=1, symbol_order=0)

int d1 (int n, int m)
{
  int j;
  int i;
  int * ps;
  int s;
  int D.3651;

  s = 0;
  ps = &s;
  i = 0;
  goto <D.3621>;
  <D.3620>:
  j = 0;
  goto <D.3619>;
  <D.3618>:
  _1 = *ps;
  _2 = j + _1;
  *ps = _2;
  j = j + 1;
  <D.3619>:
  if (j < m) goto <D.3618>; else goto <D.3616>;
  <D.3616>:
  i = i + 1;
  <D.3621>:
  if (i < n) goto <D.3620>; else goto <D.3614>;
  <D.3614>:
  D.3651 = s;
  goto <D.3653>;
  <D.3653>:
  s = {CLOBBER(eol)};
  goto <D.3652>;
  <D.3652>:
  return D.3651;
}



;; Function d2 (d2, funcdef_no=1, decl_uid=3624, cgraph_uid=2, symbol_order=1)

int d2 (int n, int f)
{
  int i;
  int c;
  int * ps;
  int s;
  int D.3658;

  s = 0;
  ps = &s;
  c = 0;
  if (f != 0) goto <D.3654>; else goto <D.3655>;
  <D.3654>:
  c = 0;
  <D.3655>:
  if (c != 0) goto <D.3656>; else goto <D.3657>;
  <D.3656>:
  g (1);
  <D.3657>:
  i = 0;
  goto <D.3633>;
  <D.3632>:
  _1 = *ps;
  _2 = i + _1;
  *ps = _2;
  i = i + 1;
  <D.3633>:
  if (i < n) goto <D.3632>; else goto <D.3630>;
  <D.3630>:
  D.3658 = s;
  goto <D.3660>;
  <D.3660>:
  s = {CLOBBER(eol)};
  goto <D.3659>;
  <D.3659>:
  return D.3658;
}



;; Function d3 (d3, funcdef_no=2, decl_uid=3636, cgraph_uid=3, symbol_order=2)

int d3 (int n, int m)
{
  int j;
  int i;
  int * ps;
  int s;
  int D.3661;

  s = 0;
  ps = &s;
  i = 0;
  goto <D.3645>;
  <D.3644>:
  _1 = *ps;
  _2 = i + _1;
  *ps = _2;
  i = i + 1;
  <D.3645>:
  if (i < n) goto <D.3644>; else goto <D.3642>;
  <D.3642>:
  j = 0;
  goto <D.3649>;
  <D.3648>:
  _3 = *ps;
  _4 = j + _3;
  *ps = _4;
  j = j + 1;
  <D.3649>:
  if (j < m) goto <D.3648>; else goto <D.3646>;
  <D.3646>:
  D.3661 = s;
  goto <D.3663>;
  <D.3663>:
  s = {CLOBBER(eol)};
  goto <D.3662>;
  <D.3662>:
  return D.3661;
}


