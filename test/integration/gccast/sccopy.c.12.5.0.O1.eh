
;; Function s1 (s1, funcdef_no=0, decl_uid=3607, cgraph_uid=1, symbol_order=0)

int s1 (int n)
{
  int i;
  int * ps;
  int s;
  int D.3643;

  s = 0;
  ps = &s;
  i = 0;
  goto <D.3615>;
  <D.3614>:
  _1 = *ps;
  _2 = i + _1;
  *ps = _2;
  i = i + 1;
  <D.3615>:
  if (i < n) goto <D.3614>; else goto <D.3612>;
  <D.3612>:
  D.3643 = s;
  goto <D.3645>;
  <D.3645>:
  s = {CLOBBER(eol)};
  goto <D.3644>;
  <D.3644>:
  return D.3643;
}



;; Function s4 (s4, funcdef_no=1, decl_uid=3618, cgraph_uid=2, symbol_order=1)

int s4 (int n, int m)
{
  int j;
  int i;
  int * ps;
  int s;
  int D.3646;

  s = 0;
  ps = &s;
  i = 0;
  goto <D.3631>;
  <D.3630>:
  j = i + 1;
  goto <D.3629>;
  <D.3628>:
  _1 = *ps;
  _2 = j + _1;
  *ps = _2;
  j = j + 1;
  <D.3629>:
  if (j < m) goto <D.3628>; else goto <D.3626>;
  <D.3626>:
  i = i + 1;
  <D.3631>:
  if (i < n) goto <D.3630>; else goto <D.3624>;
  <D.3624>:
  D.3646 = s;
  goto <D.3648>;
  <D.3648>:
  s = {CLOBBER(eol)};
  goto <D.3647>;
  <D.3647>:
  return D.3646;
}



;; Function s6 (s6, funcdef_no=2, decl_uid=3633, cgraph_uid=3, symbol_order=2)

int s6 (int n)
{
  int i;
  int * ps;
  int s;
  int D.3649;

  s = 0;
  ps = &s;
  i = 0;
  goto <D.3641>;
  <D.3640>:
  _1 = *ps;
  _2 = i + _1;
  *ps = _2;
  g (i);
  i = i + 1;
  <D.3641>:
  if (i < n) goto <D.3640>; else goto <D.3638>;
  <D.3638>:
  D.3649 = s;
  goto <D.3651>;
  <D.3651>:
  s = {CLOBBER(eol)};
  goto <D.3650>;
  <D.3650>:
  return D.3649;
}


