
;; Function u1 (u1, funcdef_no=0, decl_uid=3607, cgraph_uid=1, symbol_order=0)

int u1 (int f)
{
  int * p;
  int a;
  int D.3664;

  a = 0;
  p = &a;
  if (f != 0) goto <D.3662>; else goto <D.3663>;
  <D.3662>:
  p = &a;
  <D.3663>:
  *p = 5;
  a.0_1 = a;
  g (a.0_1);
  D.3664 = *p;
  goto <D.3666>;
  <D.3666>:
  a = {CLOBBER(eol)};
  goto <D.3665>;
  <D.3665>:
  return D.3664;
}



;; Function u2 (u2, funcdef_no=1, decl_uid=3612, cgraph_uid=2, symbol_order=1)

int u2 (int f)
{
  int * p;
  int a;
  int D.3667;

  a = f;
  p = &a;
  _1 = *p;
  D.3667 = _1 + 1;
  goto <D.3669>;
  <D.3669>:
  a = {CLOBBER(eol)};
  goto <D.3668>;
  <D.3668>:
  return D.3667;
}



;; Function u3 (u3, funcdef_no=2, decl_uid=3617, cgraph_uid=3, symbol_order=2)

int u3 (int x)
{
  int * p;
  int D.3670;

  p = &x;
  _1 = *p;
  _2 = _1 + 1;
  *p = _2;
  D.3670 = x;
  goto <D.3671>;
  <D.3671>:
  return D.3670;
}



;; Function u4 (u4, funcdef_no=3, decl_uid=3621, cgraph_uid=4, symbol_order=3)

int u4 (int n)
{
  int i;
  int * ps;
  int s;
  int D.3672;

  s = 0;
  ps = &s;
  i = 0;
  goto <D.3629>;
  <D.3628>:
  _1 = *ps;
  _2 = i + _1;
  *ps = _2;
  g (i);
  i = i + 1;
  <D.3629>:
  if (i < n) goto <D.3628>; else goto <D.3626>;
  <D.3626>:
  D.3672 = s;
  goto <D.3674>;
  <D.3674>:
  s = {CLOBBER(eol)};
  goto <D.3673>;
  <D.3673>:
  return D.3672;
}



;; Function u5 (u5, funcdef_no=4, decl_uid=3635, cgraph_uid=5, symbol_order=4)

int u5 (int f, int i)
{
  int * q;
  int arr[4];
  int D.3675;

  q = &arr;
  *q = f;
  _1 = q + 4;
  _2 = f + 1;
  *_1 = _2;
  _3 = i & 1;
  D.3675 = arr[_3];
  goto <D.3677>;
  <D.3677>:
  arr = {CLOBBER(eol)};
  goto <D.3676>;
  <D.3676>:
  return D.3675;
}



;; Function u6 (u6, funcdef_no=5, decl_uid=3640, cgraph_uid=6, symbol_order=5)

int u6 (int f)
{
  char * c;
  int a;
  int D.3678;

  a = 0;
  c = &a;
  _1 = (char) f;
  *c = _1;
  D.3678 = a;
  goto <D.3680>;
  <D.3680>:
  a = {CLOBBER(eol)};
  goto <D.3679>;
  <D.3679>:
  return D.3678;
}



;; Function u7 (u7, funcdef_no=6, decl_uid=3648, cgraph_uid=7, symbol_order=7)

int u7 (int f)
{
  int a;
  int D.3681;

  a = f;
  gp = &a;
  D.3681 = a;
  goto <D.3683>;
  <D.3683>:
  a = {CLOBBER(eol)};
  goto <D.3682>;
  <D.3682>:
  return D.3681;
}



;; Function u8 (u8, funcdef_no=7, decl_uid=3652, cgraph_uid=8, symbol_order=8)

int u8 (int f)
{
  int * p;
  int a;
  int D.3684;

  a = f;
  p = &a;
  g2 (p);
  D.3684 = a;
  goto <D.3686>;
  <D.3686>:
  a = {CLOBBER(eol)};
  goto <D.3685>;
  <D.3685>:
  return D.3684;
}



;; Function u9 (u9, funcdef_no=8, decl_uid=3657, cgraph_uid=9, symbol_order=9)

int u9 (int f)
{
  char * c;
  int a;
  int D.3687;

  a = f;
  c = &a;
  _1 = *c;
  D.3687 = (int) _1;
  goto <D.3689>;
  <D.3689>:
  a = {CLOBBER(eol)};
  goto <D.3688>;
  <D.3688>:
  return D.3687;
}


