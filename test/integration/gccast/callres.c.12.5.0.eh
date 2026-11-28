
;; Function f1 (f1, funcdef_no=0, decl_uid=3605, cgraph_uid=1, symbol_order=0)

int f1 (unsigned int x)
{
  int D.3641;

  D.3641 = __builtin_parity (x);
  goto <D.3642>;
  <D.3642>:
  return D.3641;
}



;; Function f3 (f3, funcdef_no=1, decl_uid=3608, cgraph_uid=2, symbol_order=1)

int f3 (unsigned int x)
{
  int D.3643;

  _1 = x == 0;
  D.3643 = (int) _1;
  goto <D.3644>;
  <D.3644>:
  return D.3643;
}



;; Function f4 (f4, funcdef_no=2, decl_uid=3611, cgraph_uid=3, symbol_order=2)

int f4 (unsigned int x)
{
  int D.3645;

  _1 = x | 1;
  D.3645 = __builtin_ctz (_1);
  goto <D.3646>;
  <D.3646>:
  return D.3645;
}



;; Function f5 (f5, funcdef_no=3, decl_uid=3614, cgraph_uid=4, symbol_order=3)

unsigned int f5 (unsigned int x)
{
  unsigned int D.3647;

  _1 = __builtin_bswap32 (x);
  D.3647 = __builtin_bswap32 (_1);
  goto <D.3648>;
  <D.3648>:
  return D.3647;
}



;; Function f6 (f6, funcdef_no=4, decl_uid=3617, cgraph_uid=5, symbol_order=4)

int f6 (unsigned int x)
{
  int D.3649;

  _1 = ~x;
  D.3649 = __builtin_parity (_1);
  goto <D.3650>;
  <D.3650>:
  return D.3649;
}



;; Function f7 (f7, funcdef_no=5, decl_uid=3620, cgraph_uid=6, symbol_order=5)

int f7 (short unsigned int s)
{
  int D.3651;

  _1 = (unsigned int) s;
  D.3651 = __builtin_clz (_1);
  goto <D.3652>;
  <D.3652>:
  return D.3651;
}



;; Function f8 (f8, funcdef_no=6, decl_uid=3623, cgraph_uid=7, symbol_order=6)

int f8 (int x)
{
  int D.3653;

  _1 = x == 0;
  D.3653 = (int) _1;
  goto <D.3654>;
  <D.3654>:
  return D.3653;
}



;; Function f9 (f9, funcdef_no=7, decl_uid=3626, cgraph_uid=8, symbol_order=7)

int f9 (long unsigned int x)
{
  int D.3655;

  _1 = x & 255;
  D.3655 = __builtin_popcountl (_1);
  goto <D.3656>;
  <D.3656>:
  return D.3655;
}



;; Function f10 (f10, funcdef_no=8, decl_uid=3629, cgraph_uid=9, symbol_order=8)

double f10 (double x)
{
  double D.3657;

  D.3657 = ABS_EXPR <x>;
  goto <D.3658>;
  <D.3658>:
  return D.3657;
}



;; Function f12 (f12, funcdef_no=9, decl_uid=3632, cgraph_uid=10, symbol_order=9)

int f12 (unsigned int x)
{
  int t;
  int D.3659;

  t = __builtin_popcount (x);
  D.3659 = t & 1;
  goto <D.3660>;
  <D.3660>:
  return D.3659;
}



;; Function f13 (f13, funcdef_no=10, decl_uid=3636, cgraph_uid=11, symbol_order=10)

int f13 (unsigned int x)
{
  unsigned int y;
  int t;
  int D.3661;

  t = __builtin_parity (x);
  y = ~x;
  _1 = __builtin_parity (y);
  D.3661 = t + _1;
  goto <D.3662>;
  <D.3662>:
  return D.3661;
}


