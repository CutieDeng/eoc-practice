
;; Function e1 (e1, funcdef_no=0, decl_uid=3615, cgraph_uid=1, symbol_order=0)

int e1 (int f)
{
  int a;
  int D.3656;

  a = f;
  g (&a);
  D.3656 = a;
  goto <D.3658>;
  <D.3658>:
  a = {CLOBBER(eol)};
  goto <D.3657>;
  <D.3657>:
  return D.3656;
}



;; Function e2 (e2, funcdef_no=1, decl_uid=3619, cgraph_uid=2, symbol_order=1)

void e2 (int f)
{
  int a;

  a = f;
  g (&a);
  a = {CLOBBER(eol)};
  return;
}



;; Function e3 (e3, funcdef_no=2, decl_uid=3623, cgraph_uid=3, symbol_order=2)

int e3 (int f)
{
  int a;
  int D.3661;

  a = f;
  _1 = g (&a);
  if (_1 != 0) goto <D.3659>; else goto <D.3660>;
  <D.3659>:
  D.3661 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3663>;
  <D.3660>:
  D.3661 = a;
  goto <D.3663>;
  <D.3663>:
  a = {CLOBBER(eol)};
  goto <D.3662>;
  <D.3662>:
  return D.3661;
}



;; Function e4 (e4, funcdef_no=3, decl_uid=3627, cgraph_uid=4, symbol_order=3)

int e4 (int n)
{
  int a;
  int i;
  int s;
  int D.3668;

  s = 0;
  i = 0;
  goto <D.3635>;
  <D.3634>:
  a = i;
  _1 = g (&a);
  if (_1 != 0) goto <D.3664>; else goto <D.3665>;
  <D.3664>:
  goto <D.3671>;
  <D.3665>:
  a.0_2 = a;
  if (a.0_2 != 0) goto <D.3666>; else goto <D.3667>;
  <D.3666>:
  // predicted unlikely by continue predictor.
  goto <D.3672>;
  <D.3667>:
  a.1_3 = a;
  s = s + a.1_3;
  a = {CLOBBER(eol)};
  goto <D.3670>;
  <D.3671>:
  a = {CLOBBER(eol)};
  goto <D.3632>;
  <D.3672>:
  a = {CLOBBER(eol)};
  goto <D.3633>;
  <D.3670>:
  <D.3633>:
  i = i + 1;
  <D.3635>:
  if (i < n) goto <D.3634>; else goto <D.3632>;
  <D.3632>:
  D.3668 = s;
  goto <D.3669>;
  <D.3669>:
  return D.3668;
}



;; Function e5 (e5, funcdef_no=4, decl_uid=3637, cgraph_uid=5, symbol_order=4)

int e5 (int f)
{
  int b;
  int a;
  int D.3675;

  a = f;
  g (&a);
  a.2_1 = a;
  b = a.2_1;
  g (&b);
  b.3_2 = b;
  if (b.3_2 != 0) goto <D.3673>; else goto <D.3674>;
  <D.3673>:
  D.3675 = b;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3678>;
  <D.3674>:
  b = {CLOBBER(eol)};
  goto <D.3677>;
  <D.3678>:
  b = {CLOBBER(eol)};
  goto <D.3679>;
  <D.3677>:
  D.3675 = a;
  goto <D.3679>;
  <D.3679>:
  a = {CLOBBER(eol)};
  goto <D.3676>;
  <D.3676>:
  return D.3675;
}



;; Function e6 (e6, funcdef_no=5, decl_uid=3642, cgraph_uid=6, symbol_order=5)

void e6 (int f)
{
  int a;

  if (f != 0) goto <D.3680>; else goto <D.3681>;
  <D.3680>:
  a = f;
  g (&a);
  stop ();
  <D.3681>:
  h (f);
  return;
}



;; Function e7 (e7, funcdef_no=6, decl_uid=3646, cgraph_uid=7, symbol_order=6)

int e7 (int n)
{
  int a;
  int i;
  int s;
  int D.3686;

  s = 0;
  i = 0;
  goto <D.3654>;
  <D.3653>:
  a = i;
  _1 = g (&a);
  if (_1 != 0) goto <D.3682>; else goto <D.3683>;
  <D.3682>:
  goto <D.3689>;
  <D.3683>:
  a.4_2 = a;
  if (a.4_2 > 5) goto <D.3684>; else goto <D.3685>;
  <D.3684>:
  goto <D.3689>;
  <D.3685>:
  a.5_3 = a;
  s = s + a.5_3;
  a = {CLOBBER(eol)};
  goto <D.3688>;
  <D.3689>:
  a = {CLOBBER(eol)};
  goto <D.3651>;
  <D.3688>:
  i = i + 1;
  <D.3654>:
  if (i < n) goto <D.3653>; else goto <D.3651>;
  <D.3651>:
  D.3686 = s;
  goto <D.3687>;
  <D.3687>:
  return D.3686;
}


