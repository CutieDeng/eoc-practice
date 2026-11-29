
;; Function f1 (f1, funcdef_no=0, decl_uid=3605, cgraph_uid=1, symbol_order=0)

int f1 (unsigned int x)
{
  int D.3653;

  D.3653 = __builtin_parity (x);
  goto <D.3654>;
  <D.3654>:
  return D.3653;
}



;; Function f3 (f3, funcdef_no=1, decl_uid=3608, cgraph_uid=2, symbol_order=1)

int f3 (unsigned int x)
{
  int D.3655;

  _1 = x == 0;
  D.3655 = (int) _1;
  goto <D.3656>;
  <D.3656>:
  return D.3655;
}



;; Function f4 (f4, funcdef_no=2, decl_uid=3611, cgraph_uid=3, symbol_order=2)

int f4 (unsigned int x)
{
  int D.3657;

  _1 = x | 1;
  D.3657 = __builtin_ctz (_1);
  goto <D.3658>;
  <D.3658>:
  return D.3657;
}



;; Function f5 (f5, funcdef_no=3, decl_uid=3614, cgraph_uid=4, symbol_order=3)

unsigned int f5 (unsigned int x)
{
  unsigned int D.3659;

  _1 = __builtin_bswap32 (x);
  D.3659 = __builtin_bswap32 (_1);
  goto <D.3660>;
  <D.3660>:
  return D.3659;
}



;; Function f6 (f6, funcdef_no=4, decl_uid=3617, cgraph_uid=5, symbol_order=4)

int f6 (unsigned int x)
{
  int D.3661;

  _1 = ~x;
  D.3661 = __builtin_parity (_1);
  goto <D.3662>;
  <D.3662>:
  return D.3661;
}



;; Function f7 (f7, funcdef_no=5, decl_uid=3620, cgraph_uid=6, symbol_order=5)

int f7 (short unsigned int s)
{
  int D.3663;

  _1 = (unsigned int) s;
  D.3663 = __builtin_clz (_1);
  goto <D.3664>;
  <D.3664>:
  return D.3663;
}



;; Function f8 (f8, funcdef_no=6, decl_uid=3623, cgraph_uid=7, symbol_order=6)

int f8 (int x)
{
  int D.3665;

  _1 = x == 0;
  D.3665 = (int) _1;
  goto <D.3666>;
  <D.3666>:
  return D.3665;
}



;; Function f9 (f9, funcdef_no=7, decl_uid=3626, cgraph_uid=8, symbol_order=7)

int f9 (long unsigned int x)
{
  int D.3667;

  _1 = x & 255;
  D.3667 = __builtin_popcountl (_1);
  goto <D.3668>;
  <D.3668>:
  return D.3667;
}



;; Function f12 (f12, funcdef_no=8, decl_uid=3629, cgraph_uid=9, symbol_order=8)

int f12 (unsigned int x)
{
  int t;
  int D.3669;

  t = __builtin_popcount (x);
  D.3669 = t & 1;
  goto <D.3670>;
  <D.3670>:
  return D.3669;
}



;; Function f13 (f13, funcdef_no=9, decl_uid=3633, cgraph_uid=10, symbol_order=9)

int f13 (unsigned int x)
{
  unsigned int y;
  int t;
  int D.3671;

  t = __builtin_parity (x);
  y = ~x;
  _1 = __builtin_parity (y);
  D.3671 = t + _1;
  goto <D.3672>;
  <D.3672>:
  return D.3671;
}



;; Function f14 (f14, funcdef_no=10, decl_uid=3638, cgraph_uid=11, symbol_order=10)

int f14 (unsigned int x)
{
  int c;
  int D.3675;

  _1 = x & 15;
  c = __builtin_popcount (_1);
  if (c > 4) goto <D.3673>; else goto <D.3674>;
  <D.3673>:
  D.3675 = 7;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3676>;
  <D.3674>:
  D.3675 = c;
  goto <D.3676>;
  <D.3676>:
  return D.3675;
}



;; Function f15 (f15, funcdef_no=11, decl_uid=3642, cgraph_uid=12, symbol_order=11)

int f15 (short unsigned int s)
{
  int c;
  int D.3679;

  _1 = (unsigned int) s;
  c = __builtin_clz (_1);
  if (c <= 15) goto <D.3677>; else goto <D.3678>;
  <D.3677>:
  D.3679 = 9;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3680>;
  <D.3678>:
  D.3679 = c;
  goto <D.3680>;
  <D.3680>:
  return D.3679;
}



;; Function f2 (f2, funcdef_no=12, decl_uid=3646, cgraph_uid=13, symbol_order=12)

int f2 (unsigned char c)
{
  int D.3681;

  _1 = (unsigned int) c;
  D.3681 = __builtin_popcount (_1);
  goto <D.3682>;
  <D.3682>:
  return D.3681;
}



;; Function f16 (f16, funcdef_no=13, decl_uid=3649, cgraph_uid=14, symbol_order=13)

int f16 (unsigned int x)
{
  int c;
  int D.3685;

  _1 = x | 1;
  _2 = (int) _1;
  c = __builtin_ffs (_2);
  if (c == 0) goto <D.3683>; else goto <D.3684>;
  <D.3683>:
  D.3685 = 5;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3686>;
  <D.3684>:
  D.3685 = c;
  goto <D.3686>;
  <D.3686>:
  return D.3685;
}


