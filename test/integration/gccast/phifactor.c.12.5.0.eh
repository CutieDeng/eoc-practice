
;; Function f1 (f1, funcdef_no=0, decl_uid=3605, cgraph_uid=1, symbol_order=0)

int f1 (unsigned int a)
{
  int r;
  int D.3656;

  r = (int) a;
  if (a > 1) goto <D.3654>; else goto <D.3655>;
  <D.3654>:
  r = 0;
  <D.3655>:
  D.3656 = r;
  goto <D.3657>;
  <D.3657>:
  return D.3656;
}



;; Function f2 (f2, funcdef_no=1, decl_uid=3611, cgraph_uid=2, symbol_order=1)

long int f2 (int c, int a, int b)
{
  long int r;
  long int D.3661;

  if (c != 0) goto <D.3658>; else goto <D.3659>;
  <D.3658>:
  r = (long int) a;
  goto <D.3660>;
  <D.3659>:
  r = (long int) b;
  <D.3660>:
  D.3661 = r;
  goto <D.3662>;
  <D.3662>:
  return D.3661;
}



;; Function f3 (f3, funcdef_no=2, decl_uid=3617, cgraph_uid=3, symbol_order=2)

long int f3 (int c, int a, long int b)
{
  long int r;
  long int D.3665;

  r = b;
  if (c != 0) goto <D.3663>; else goto <D.3664>;
  <D.3663>:
  r = (long int) a;
  <D.3664>:
  D.3665 = r;
  goto <D.3666>;
  <D.3666>:
  return D.3665;
}



;; Function f4 (f4, funcdef_no=3, decl_uid=3621, cgraph_uid=4, symbol_order=3)

long int f4 (int a)
{
  long int r;
  long int D.3669;

  r = 5;
  if (a <= 4) goto <D.3667>; else goto <D.3668>;
  <D.3667>:
  r = (long int) a;
  <D.3668>:
  D.3669 = r;
  goto <D.3670>;
  <D.3670>:
  return D.3669;
}



;; Function f5 (f5, funcdef_no=4, decl_uid=3627, cgraph_uid=5, symbol_order=4)

int f5 (int c, int a, int b)
{
  int r;
  int D.3674;

  if (c != 0) goto <D.3671>; else goto <D.3672>;
  <D.3671>:
  r = -a;
  goto <D.3673>;
  <D.3672>:
  r = -b;
  <D.3673>:
  D.3674 = r;
  goto <D.3675>;
  <D.3675>:
  return D.3674;
}



;; Function f6 (f6, funcdef_no=5, decl_uid=3633, cgraph_uid=6, symbol_order=5)

int f6 (int c, int a, int b)
{
  int r;
  int D.3678;

  r = -b;
  if (c != 0) goto <D.3676>; else goto <D.3677>;
  <D.3676>:
  r = -a;
  <D.3677>:
  D.3678 = r;
  goto <D.3679>;
  <D.3679>:
  return D.3678;
}



;; Function f7 (f7, funcdef_no=6, decl_uid=3638, cgraph_uid=7, symbol_order=6)

int f7 (_Bool c, _Bool x)
{
  int r;
  int D.3682;

  r = 0;
  if (c != 0) goto <D.3680>; else goto <D.3681>;
  <D.3680>:
  r = (int) x;
  <D.3681>:
  D.3682 = r;
  goto <D.3683>;
  <D.3683>:
  return D.3682;
}



;; Function f8 (f8, funcdef_no=7, decl_uid=3643, cgraph_uid=8, symbol_order=7)

unsigned int f8 (unsigned char a, int c)
{
  unsigned int r;
  unsigned int D.3686;

  r = 300;
  if (c != 0) goto <D.3684>; else goto <D.3685>;
  <D.3684>:
  r = (unsigned int) a;
  <D.3685>:
  D.3686 = r;
  goto <D.3687>;
  <D.3687>:
  return D.3686;
}



;; Function f9 (f9, funcdef_no=8, decl_uid=3649, cgraph_uid=9, symbol_order=8)

long int f9 (int c, int a, int b)
{
  int t;
  long int r;
  long int D.3690;

  r = 0;
  if (c != 0) goto <D.3688>; else goto <D.3689>;
  <D.3688>:
  t = a * b;
  r = (long int) t;
  <D.3689>:
  D.3690 = r;
  goto <D.3691>;
  <D.3691>:
  return D.3690;
}


