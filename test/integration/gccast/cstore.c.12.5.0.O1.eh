
;; Function f (f, funcdef_no=0, decl_uid=3610, cgraph_uid=1, symbol_order=0)

int f (int n)
{
  struct 
  {
    const char * d;
    unsigned char r;
  } os[2];
  int s;
  int i;
  int D.3661;
  int D.3658;

  s = 0;
  os = *lC2;
  if (n < 0) goto <D.3656>; else goto <D.3657>;
  <D.3656>:
  D.3658 = 0;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3663>;
  <D.3657>:
  force.0_1 = force;
  if (force.0_1 != 0) goto <D.3659>; else goto <D.3660>;
  <D.3659>:
  os[1].r = 0;
  <D.3660>:
  i = 0;
  goto <D.3621>;
  <D.3620>:
  _2 = os[i].r;
  _3 = (int) _2;
  D.3661 = g (_3);
  s = D.3661 + s;
  i = i + 1;
  <D.3621>:
  if (i <= 1) goto <D.3620>; else goto <D.3618>;
  <D.3618>:
  D.3658 = s;
  goto <D.3663>;
  <D.3663>:
  os = {CLOBBER(eol)};
  goto <D.3662>;
  <D.3662>:
  return D.3658;
}



;; Function h (h, funcdef_no=1, decl_uid=3625, cgraph_uid=2, symbol_order=1)

void h (int * p, int c, int a)
{
  *p = a;
  if (c != 0) goto <D.3664>; else goto <D.3665>;
  <D.3664>:
  *p = 5;
  <D.3665>:
  return;
}



;; Function k (k, funcdef_no=2, decl_uid=3629, cgraph_uid=3, symbol_order=2)

void k (int * p, int c)
{
  if (c != 0) goto <D.3666>; else goto <D.3667>;
  <D.3666>:
  *p = 5;
  <D.3667>:
  return;
}



;; Function m (m, funcdef_no=3, decl_uid=3635, cgraph_uid=4, symbol_order=3)

void m (int * p, int c, int a, int b)
{
  if (c != 0) goto <D.3668>; else goto <D.3669>;
  <D.3668>:
  *p = a;
  goto <D.3670>;
  <D.3669>:
  *p = b;
  <D.3670>:
  return;
}



;; Function q (q, funcdef_no=4, decl_uid=3638, cgraph_uid=5, symbol_order=4)

int q (int c)
{
  int x;
  int D.3673;

  x = 1;
  take (&x);
  if (c != 0) goto <D.3671>; else goto <D.3672>;
  <D.3671>:
  x = 2;
  <D.3672>:
  D.3673 = x;
  goto <D.3675>;
  <D.3675>:
  x = {CLOBBER(eol)};
  goto <D.3674>;
  <D.3674>:
  return D.3673;
}



;; Function r (r, funcdef_no=5, decl_uid=3644, cgraph_uid=6, symbol_order=5)

int r (int c, int i, int j)
{
  int a[4];
  int D.3678;

  a[0] = 1;
  a[1] = 2;
  a[2] = 3;
  a[3] = 4;
  if (c != 0) goto <D.3676>; else goto <D.3677>;
  <D.3676>:
  a[i] = 0;
  <D.3677>:
  _1 = a[j];
  D.3678 = g (_1);
  goto <D.3680>;
  <D.3680>:
  a = {CLOBBER(eol)};
  goto <D.3679>;
  <D.3679>:
  return D.3678;
}



;; Function t (t, funcdef_no=6, decl_uid=3650, cgraph_uid=7, symbol_order=6)

void t (int * p, int c, int a)
{
  *p = a;
  g (1);
  if (c != 0) goto <D.3681>; else goto <D.3682>;
  <D.3681>:
  *p = 5;
  <D.3682>:
  return;
}


