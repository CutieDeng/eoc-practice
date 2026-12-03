
;; Function e2 (e2, funcdef_no=0, decl_uid=3610, cgraph_uid=1, symbol_order=0)

void e2 (unsigned char a, unsigned char b)
{
  int o;
  int r;
  complex int D.3663;

  _1 = (int) a;
  _2 = (int) b;
  D.3663 = .ADD_OVERFLOW (_1, _2);
  _3 = REALPART_EXPR <D.3663>;
  r = _3;
  _4 = IMAGPART_EXPR <D.3663>;
  _5 = (_Bool) _4;
  o = (int) _5;
  h (o);
  if (o != 0) goto <D.3664>; else goto <D.3665>;
  <D.3664>:
  g1 ();
  <D.3665>:
  r.0_6 = r;
  h (r.0_6);
  r = {CLOBBER(eol)};
  return;
}



;; Function e3 (e3, funcdef_no=1, decl_uid=3616, cgraph_uid=2, symbol_order=1)

void e3 (unsigned char a, unsigned char b)
{
  int r;
  complex int D.3666;

  _1 = (int) a;
  _2 = (int) b;
  D.3666 = .ADD_OVERFLOW (_1, _2);
  _3 = REALPART_EXPR <D.3666>;
  r = _3;
  r.1_4 = r;
  h (r.1_4);
  r.2_5 = r;
  if (r.2_5 > 510) goto <D.3667>; else goto <D.3668>;
  <D.3667>:
  g1 ();
  <D.3668>:
  r = {CLOBBER(eol)};
  return;
}



;; Function e11 (e11, funcdef_no=2, decl_uid=3621, cgraph_uid=3, symbol_order=2)

void e11 (int a, int b)
{
  int o;
  int r;
  complex int D.3673;

  a.3_1 = (unsigned int) a;
  _2 = a.3_1 + 4294967295;
  if (_2 <= 98) goto <D.3669>; else goto <D.3670>;
  <D.3669>:
  b.4_3 = (unsigned int) b;
  _4 = b.4_3 + 4294967295;
  if (_4 <= 98) goto <D.3671>; else goto <D.3672>;
  <D.3671>:
  D.3673 = .SUB_OVERFLOW (a, b);
  _5 = REALPART_EXPR <D.3673>;
  r = _5;
  _6 = IMAGPART_EXPR <D.3673>;
  _7 = (_Bool) _6;
  o = (int) _7;
  h (o);
  if (o != 0) goto <D.3674>; else goto <D.3675>;
  <D.3674>:
  g1 ();
  <D.3675>:
  r.5_8 = r;
  h (r.5_8);
  r = {CLOBBER(eol)};
  <D.3672>:
  <D.3670>:
  return;
}



;; Function e12 (e12, funcdef_no=3, decl_uid=3627, cgraph_uid=4, symbol_order=3)

void e12 (unsigned char a, unsigned char b)
{
  int r;
  complex int D.3676;

  _1 = (int) a;
  _2 = (int) b;
  D.3676 = .MUL_OVERFLOW (_1, _2);
  _3 = REALPART_EXPR <D.3676>;
  r = _3;
  r.6_4 = r;
  h (r.6_4);
  r.7_5 = r;
  if (r.7_5 < 0) goto <D.3677>; else goto <D.3678>;
  <D.3677>:
  g1 ();
  <D.3678>:
  r = {CLOBBER(eol)};
  return;
}



;; Function e13 (e13, funcdef_no=4, decl_uid=3632, cgraph_uid=5, symbol_order=4)

void e13 (unsigned int a, unsigned int b)
{
  int o;
  unsigned int r;
  __complex__ unsigned int D.3679;

  D.3679 = .SUB_OVERFLOW (a, b);
  _1 = REALPART_EXPR <D.3679>;
  r = _1;
  _2 = IMAGPART_EXPR <D.3679>;
  _3 = (_Bool) _2;
  o = (int) _3;
  h (o);
  if (o != 0) goto <D.3680>; else goto <D.3681>;
  <D.3680>:
  g1 ();
  <D.3681>:
  r.8_4 = r;
  r.9_5 = (int) r.8_4;
  h (r.9_5);
  r = {CLOBBER(eol)};
  return;
}



;; Function e14 (e14, funcdef_no=5, decl_uid=3638, cgraph_uid=6, symbol_order=5)

void e14 (unsigned char a, unsigned char b)
{
  int o;
  unsigned char r;
  __complex__ unsigned char D.3684;

  _1 = a > 200;
  _2 = b > 200;
  _3 = _1 & _2;
  if (_3 != 0) goto <D.3682>; else goto <D.3683>;
  <D.3682>:
  _4 = (int) a;
  _5 = (int) b;
  D.3684 = .ADD_OVERFLOW (_4, _5);
  _6 = REALPART_EXPR <D.3684>;
  r = _6;
  _7 = IMAGPART_EXPR <D.3684>;
  _8 = (_Bool) _7;
  o = (int) _8;
  h (o);
  if (o == 0) goto <D.3685>; else goto <D.3686>;
  <D.3685>:
  g1 ();
  <D.3686>:
  r.10_9 = r;
  _10 = (int) r.10_9;
  h (_10);
  r = {CLOBBER(eol)};
  <D.3683>:
  return;
}



;; Function e15 (e15, funcdef_no=6, decl_uid=3643, cgraph_uid=7, symbol_order=6)

void e15 (int a)
{
  int o;
  int r;
  complex int D.3689;

  a.11_1 = (unsigned int) a;
  _2 = a.11_1 + 4294967295;
  if (_2 <= 998) goto <D.3687>; else goto <D.3688>;
  <D.3687>:
  D.3689 = .ADD_OVERFLOW (a, 5);
  _3 = REALPART_EXPR <D.3689>;
  r = _3;
  _4 = IMAGPART_EXPR <D.3689>;
  _5 = (_Bool) _4;
  o = (int) _5;
  h (o);
  if (o != 0) goto <D.3690>; else goto <D.3691>;
  <D.3690>:
  g1 ();
  <D.3691>:
  r.12_6 = r;
  h (r.12_6);
  r.13_7 = r;
  if (r.13_7 > 1004) goto <D.3692>; else goto <D.3693>;
  <D.3692>:
  g1 ();
  <D.3693>:
  <D.3688>:
  r = {CLOBBER(eol)};
  return;
}



;; Function e16 (e16, funcdef_no=7, decl_uid=3649, cgraph_uid=8, symbol_order=7)

void e16 (signed char a, signed char b)
{
  int o;
  int r;
  complex int D.3694;

  _1 = (int) a;
  _2 = (int) b;
  D.3694 = .MUL_OVERFLOW (_1, _2);
  _3 = REALPART_EXPR <D.3694>;
  r = _3;
  _4 = IMAGPART_EXPR <D.3694>;
  _5 = (_Bool) _4;
  o = (int) _5;
  h (o);
  if (o != 0) goto <D.3695>; else goto <D.3696>;
  <D.3695>:
  g1 ();
  <D.3696>:
  r.14_6 = r;
  if (r.14_6 > 16384) goto <D.3697>; else goto <D.3698>;
  <D.3697>:
  g1 ();
  <D.3698>:
  r = {CLOBBER(eol)};
  return;
}



;; Function e17 (e17, funcdef_no=8, decl_uid=3654, cgraph_uid=9, symbol_order=8)

void e17 (unsigned int x)
{
  unsigned int r;
  __complex__ unsigned int D.3701;

  if (x > 4294967290) goto <D.3699>; else goto <D.3700>;
  <D.3699>:
  D.3701 = .ADD_OVERFLOW (x, 1);
  _1 = REALPART_EXPR <D.3701>;
  r = _1;
  r.15_2 = r;
  r.16_3 = (int) r.15_2;
  h (r.16_3);
  r.17_4 = r;
  _5 = r.17_4 + 4294967290;
  if (_5 <= 4294967284) goto <D.3702>; else goto <D.3703>;
  <D.3702>:
  g1 ();
  <D.3703>:
  r = {CLOBBER(eol)};
  <D.3700>:
  return;
}



;; Function e18 (e18, funcdef_no=9, decl_uid=3659, cgraph_uid=10, symbol_order=9)

void e18 (int a, int b)
{
  int r;
  complex int D.3704;

  D.3704 = .MUL_OVERFLOW (a, b);
  _1 = REALPART_EXPR <D.3704>;
  r = _1;
  _2 = IMAGPART_EXPR <D.3704>;
  _3 = (_Bool) _2;
  if (_3 != 0) goto <D.3705>; else goto <D.3706>;
  <D.3705>:
  g1 ();
  <D.3706>:
  r = {CLOBBER(eol)};
  return;
}


