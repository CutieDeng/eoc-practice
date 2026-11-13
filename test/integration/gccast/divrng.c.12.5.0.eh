
;; Function r1 (r1, funcdef_no=0, decl_uid=3607, cgraph_uid=1, symbol_order=0)

int r1 (int a)
{
  int t;
  int D.3654;

  t = a / 16;
  g (t);
  if (t > 200000000) goto <D.3652>; else goto <D.3653>;
  <D.3652>:
  D.3654 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3655>;
  <D.3653>:
  D.3654 = 0;
  goto <D.3655>;
  <D.3655>:
  return D.3654;
}



;; Function r2 (r2, funcdef_no=1, decl_uid=3612, cgraph_uid=2, symbol_order=1)

unsigned int r2 (unsigned int u, unsigned int * p)
{
  unsigned int t;
  unsigned int D.3658;

  t = u / 3;
  *p = t;
  if (t > 1500000000) goto <D.3656>; else goto <D.3657>;
  <D.3656>:
  D.3658 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3659>;
  <D.3657>:
  D.3658 = 0;
  goto <D.3659>;
  <D.3659>:
  return D.3658;
}



;; Function r3 (r3, funcdef_no=2, decl_uid=3618, cgraph_uid=3, symbol_order=2)

int r3 (int n, int a, int * q)
{
  int d;
  int i;
  int s;
  int D.3660;

  s = 0;
  i = 0;
  goto <D.3626>;
  <D.3625>:
  d = a / 8;
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = q + _2;
  *_3 = d;
  _4 = d > 300000000;
  _5 = (int) _4;
  s = s + _5;
  i = i + 1;
  <D.3626>:
  if (i < n) goto <D.3625>; else goto <D.3623>;
  <D.3623>:
  D.3660 = s;
  goto <D.3661>;
  <D.3661>:
  return D.3660;
}



;; Function r4 (r4, funcdef_no=3, decl_uid=3629, cgraph_uid=4, symbol_order=3)

int r4 (unsigned char c, int * p)
{
  int t;
  int D.3662;

  _1 = c / 5;
  t = (int) _1;
  *p = t;
  _2 = t <= 59;
  D.3662 = (int) _2;
  goto <D.3663>;
  <D.3663>:
  return D.3662;
}



;; Function r5 (r5, funcdef_no=4, decl_uid=3633, cgraph_uid=5, symbol_order=4)

int r5 (int a)
{
  int t;
  int D.3664;

  t = a / 10;
  _1 = t == 3;
  D.3664 = (int) _1;
  goto <D.3665>;
  <D.3665>:
  return D.3664;
}



;; Function r6 (r6, funcdef_no=5, decl_uid=3637, cgraph_uid=6, symbol_order=5)

int r6 (int a)
{
  int t;
  int D.3666;

  t = a / -4;
  _1 = t > 5;
  D.3666 = (int) _1;
  goto <D.3667>;
  <D.3667>:
  return D.3666;
}



;; Function r7 (r7, funcdef_no=6, decl_uid=3641, cgraph_uid=7, symbol_order=6)

int r7 (int a)
{
  int t;
  int D.3668;

  t = a / 4;
  _1 = t != 0;
  D.3668 = (int) _1;
  goto <D.3669>;
  <D.3669>:
  return D.3668;
}



;; Function r8 (r8, funcdef_no=7, decl_uid=3647, cgraph_uid=8, symbol_order=7)

int r8 (int a, int b, int * p)
{
  int u;
  int t;
  int D.3670;

  t = a / 8;
  u = t + b;
  *p = u;
  D.3670 = t + 1;
  goto <D.3671>;
  <D.3671>:
  return D.3670;
}


