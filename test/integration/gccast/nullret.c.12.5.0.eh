
;; Function u1 (u1, funcdef_no=0, decl_uid=3615, cgraph_uid=1, symbol_order=0)

void * u1 (void * p)
{
  void * D.3669;

  if (p == 0B) goto <D.3667>; else goto <D.3668>;
  <D.3667>:
  D.3669 = 0B;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3670>;
  <D.3668>:
  D.3669 = g (p);
  goto <D.3670>;
  <D.3670>:
  return D.3669;
}



;; Function u2 (u2, funcdef_no=1, decl_uid=3618, cgraph_uid=2, symbol_order=1)

void * u2 (void * p)
{
  void * D.3673;

  if (p != 0B) goto <D.3671>; else goto <D.3672>;
  <D.3671>:
  D.3673 = g (p);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3674>;
  <D.3672>:
  D.3673 = 0B;
  goto <D.3674>;
  <D.3674>:
  return D.3673;
}



;; Function u3 (u3, funcdef_no=2, decl_uid=3621, cgraph_uid=3, symbol_order=2)

int u3 (int x)
{
  int D.3677;

  if (x == 5) goto <D.3675>; else goto <D.3676>;
  <D.3675>:
  D.3677 = 5;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3678>;
  <D.3676>:
  D.3677 = h (x);
  goto <D.3678>;
  <D.3678>:
  return D.3677;
}



;; Function u4 (u4, funcdef_no=3, decl_uid=3624, cgraph_uid=4, symbol_order=3)

int u4 (_Bool b)
{
  int D.3681;

  if (b != 0) goto <D.3679>; else goto <D.3680>;
  <D.3679>:
  D.3681 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3682>;
  <D.3680>:
  D.3681 = h (2);
  goto <D.3682>;
  <D.3682>:
  return D.3681;
}



;; Function u5 (u5, funcdef_no=4, decl_uid=3630, cgraph_uid=5, symbol_order=4)

_Bool u5 (_Bool b, _Bool c)
{
  _Bool D.3685;

  if (b != 0) goto <D.3683>; else goto <D.3684>;
  <D.3683>:
  D.3685 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3686>;
  <D.3684>:
  D.3685 = hb (c);
  goto <D.3686>;
  <D.3686>:
  return D.3685;
}



;; Function u6 (u6, funcdef_no=5, decl_uid=3633, cgraph_uid=6, symbol_order=5)

int u6 (int x)
{
  int r;
  int D.3687;

  switch (x) <default: <D.3638>, case 1: <D.3636>, case 700: <D.3637>>
  <D.3636>:
  r = 1;
  goto <D.3639>;
  <D.3637>:
  r = 700;
  goto <D.3639>;
  <D.3638>:
  r = k ();
  goto <D.3639>;
  <D.3639>:
  D.3687 = r;
  goto <D.3688>;
  <D.3688>:
  return D.3687;
}



;; Function u7 (u7, funcdef_no=6, decl_uid=3641, cgraph_uid=7, symbol_order=6)

short int u7 (short int x)
{
  short int D.3691;

  if (x == 3) goto <D.3689>; else goto <D.3690>;
  <D.3689>:
  D.3691 = 3;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3692>;
  <D.3690>:
  D.3691 = hs (x);
  goto <D.3692>;
  <D.3692>:
  return D.3691;
}



;; Function u8 (u8, funcdef_no=7, decl_uid=3644, cgraph_uid=8, symbol_order=7)

double u8 (double x)
{
  double D.3695;

  if (x == 0.0) goto <D.3693>; else goto <D.3694>;
  <D.3693>:
  D.3695 = 0.0;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3696>;
  <D.3694>:
  D.3695 = hd (x);
  goto <D.3696>;
  <D.3696>:
  return D.3695;
}



;; Function u9 (u9, funcdef_no=8, decl_uid=3647, cgraph_uid=9, symbol_order=8)

double u9 (double x)
{
  double D.3699;

  if (x == 2.0e+0) goto <D.3697>; else goto <D.3698>;
  <D.3697>:
  D.3699 = 2.0e+0;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3700>;
  <D.3698>:
  D.3699 = hd (x);
  goto <D.3700>;
  <D.3700>:
  return D.3699;
}



;; Function u10 (u10, funcdef_no=9, decl_uid=3651, cgraph_uid=10, symbol_order=9)

int u10 (int * a, int n)
{
  int i;
  int D.3703;

  i = 0;
  goto <D.3657>;
  <D.3656>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = a + _2;
  _4 = *_3;
  if (_4 == 0) goto <D.3701>; else goto <D.3702>;
  <D.3701>:
  D.3703 = 0;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3704>;
  <D.3702>:
  i = i + 1;
  <D.3657>:
  if (i < n) goto <D.3656>; else goto <D.3654>;
  <D.3654>:
  D.3703 = n;
  goto <D.3704>;
  <D.3704>:
  return D.3703;
}



;; Function u11 (u11, funcdef_no=10, decl_uid=3660, cgraph_uid=11, symbol_order=10)

int u11 (int x, int y)
{
  int D.3709;

  if (x == 4) goto <D.3705>; else goto <D.3706>;
  <D.3705>:
  if (y > 0) goto <D.3707>; else goto <D.3708>;
  <D.3707>:
  D.3709 = 4;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3710>;
  <D.3708>:
  D.3709 = h (y);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3710>;
  <D.3706>:
  D.3709 = h (x);
  goto <D.3710>;
  <D.3710>:
  return D.3709;
}



;; Function u13 (u13, funcdef_no=11, decl_uid=3664, cgraph_uid=12, symbol_order=11)

int u13 (int a, int b)
{
  int D.3713;

  if (a == b) goto <D.3711>; else goto <D.3712>;
  <D.3711>:
  D.3713 = b;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3714>;
  <D.3712>:
  D.3713 = h (a);
  goto <D.3714>;
  <D.3714>:
  return D.3713;
}


