
;; Function f1 (f1, funcdef_no=0, decl_uid=3605, cgraph_uid=1, symbol_order=0)

int f1 (unsigned int x)
{
  int D.3646;

  D.3646 = __builtin_parity (x);
  goto <D.3647>;
  <D.3647>:
  return D.3646;
}



;; Function f3 (f3, funcdef_no=1, decl_uid=3608, cgraph_uid=2, symbol_order=1)

int f3 (unsigned int x)
{
  int D.3648;

  _1 = x == 0;
  D.3648 = (int) _1;
  goto <D.3649>;
  <D.3649>:
  return D.3648;
}



;; Function f4 (f4, funcdef_no=2, decl_uid=3611, cgraph_uid=3, symbol_order=2)

int f4 (unsigned int x)
{
  int D.3650;

  _1 = x | 1;
  D.3650 = __builtin_ctz (_1);
  goto <D.3651>;
  <D.3651>:
  return D.3650;
}



;; Function f5 (f5, funcdef_no=3, decl_uid=3614, cgraph_uid=4, symbol_order=3)

unsigned int f5 (unsigned int x)
{
  unsigned int D.3652;

  _1 = __builtin_bswap32 (x);
  D.3652 = __builtin_bswap32 (_1);
  goto <D.3653>;
  <D.3653>:
  return D.3652;
}



;; Function f6 (f6, funcdef_no=4, decl_uid=3617, cgraph_uid=5, symbol_order=4)

int f6 (unsigned int x)
{
  int D.3654;

  _1 = ~x;
  D.3654 = __builtin_parity (_1);
  goto <D.3655>;
  <D.3655>:
  return D.3654;
}



;; Function f7 (f7, funcdef_no=5, decl_uid=3620, cgraph_uid=6, symbol_order=5)

int f7 (short unsigned int s)
{
  int D.3656;

  _1 = (unsigned int) s;
  D.3656 = __builtin_clz (_1);
  goto <D.3657>;
  <D.3657>:
  return D.3656;
}



;; Function f8 (f8, funcdef_no=6, decl_uid=3623, cgraph_uid=7, symbol_order=6)

int f8 (int x)
{
  int D.3658;

  _1 = x == 0;
  D.3658 = (int) _1;
  goto <D.3659>;
  <D.3659>:
  return D.3658;
}



;; Function f9 (f9, funcdef_no=7, decl_uid=3626, cgraph_uid=8, symbol_order=7)

int f9 (long unsigned int x)
{
  int D.3660;

  _1 = x & 255;
  D.3660 = __builtin_popcountl (_1);
  goto <D.3661>;
  <D.3661>:
  return D.3660;
}



;; Function f12 (f12, funcdef_no=8, decl_uid=3629, cgraph_uid=9, symbol_order=8)

int f12 (unsigned int x)
{
  int t;
  int D.3662;

  t = __builtin_popcount (x);
  D.3662 = t & 1;
  goto <D.3663>;
  <D.3663>:
  return D.3662;
}



;; Function f13 (f13, funcdef_no=9, decl_uid=3633, cgraph_uid=10, symbol_order=9)

int f13 (unsigned int x)
{
  unsigned int y;
  int t;
  int D.3664;

  t = __builtin_parity (x);
  y = ~x;
  _1 = __builtin_parity (y);
  D.3664 = t + _1;
  goto <D.3665>;
  <D.3665>:
  return D.3664;
}



;; Function f14 (f14, funcdef_no=10, decl_uid=3638, cgraph_uid=11, symbol_order=10)

int f14 (unsigned int x)
{
  int c;
  int D.3668;

  _1 = x & 15;
  c = __builtin_popcount (_1);
  if (c > 4) goto <D.3666>; else goto <D.3667>;
  <D.3666>:
  D.3668 = 7;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3669>;
  <D.3667>:
  D.3668 = c;
  goto <D.3669>;
  <D.3669>:
  return D.3668;
}



;; Function f15 (f15, funcdef_no=11, decl_uid=3642, cgraph_uid=12, symbol_order=11)

int f15 (short unsigned int s)
{
  int c;
  int D.3672;

  _1 = (unsigned int) s;
  c = __builtin_clz (_1);
  if (c <= 15) goto <D.3670>; else goto <D.3671>;
  <D.3670>:
  D.3672 = 9;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3673>;
  <D.3671>:
  D.3672 = c;
  goto <D.3673>;
  <D.3673>:
  return D.3672;
}


