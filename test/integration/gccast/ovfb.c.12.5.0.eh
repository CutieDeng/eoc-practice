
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
  complex int D.3677;

  if (a > 0) goto <D.3669>; else goto <D.3670>;
  <D.3669>:
  if (a <= 99) goto <D.3671>; else goto <D.3672>;
  <D.3671>:
  if (b > 0) goto <D.3673>; else goto <D.3674>;
  <D.3673>:
  if (b <= 99) goto <D.3675>; else goto <D.3676>;
  <D.3675>:
  D.3677 = .SUB_OVERFLOW (a, b);
  _1 = REALPART_EXPR <D.3677>;
  r = _1;
  _2 = IMAGPART_EXPR <D.3677>;
  _3 = (_Bool) _2;
  o = (int) _3;
  h (o);
  if (o != 0) goto <D.3678>; else goto <D.3679>;
  <D.3678>:
  g1 ();
  <D.3679>:
  r.3_4 = r;
  h (r.3_4);
  r = {CLOBBER(eol)};
  <D.3676>:
  <D.3674>:
  <D.3672>:
  <D.3670>:
  return;
}



;; Function e12 (e12, funcdef_no=3, decl_uid=3627, cgraph_uid=4, symbol_order=3)

void e12 (unsigned char a, unsigned char b)
{
  int r;
  complex int D.3680;

  _1 = (int) a;
  _2 = (int) b;
  D.3680 = .MUL_OVERFLOW (_1, _2);
  _3 = REALPART_EXPR <D.3680>;
  r = _3;
  r.4_4 = r;
  h (r.4_4);
  r.5_5 = r;
  if (r.5_5 < 0) goto <D.3681>; else goto <D.3682>;
  <D.3681>:
  g1 ();
  <D.3682>:
  r = {CLOBBER(eol)};
  return;
}



;; Function e13 (e13, funcdef_no=4, decl_uid=3632, cgraph_uid=5, symbol_order=4)

void e13 (unsigned int a, unsigned int b)
{
  int o;
  unsigned int r;
  __complex__ unsigned int D.3683;

  D.3683 = .SUB_OVERFLOW (a, b);
  _1 = REALPART_EXPR <D.3683>;
  r = _1;
  _2 = IMAGPART_EXPR <D.3683>;
  _3 = (_Bool) _2;
  o = (int) _3;
  h (o);
  if (o != 0) goto <D.3684>; else goto <D.3685>;
  <D.3684>:
  g1 ();
  <D.3685>:
  r.6_4 = r;
  r.7_5 = (int) r.6_4;
  h (r.7_5);
  r = {CLOBBER(eol)};
  return;
}



;; Function e14 (e14, funcdef_no=5, decl_uid=3638, cgraph_uid=6, symbol_order=5)

void e14 (unsigned char a, unsigned char b)
{
  int o;
  unsigned char r;
  __complex__ unsigned char D.3690;

  if (a > 200) goto <D.3686>; else goto <D.3687>;
  <D.3686>:
  if (b > 200) goto <D.3688>; else goto <D.3689>;
  <D.3688>:
  _1 = (int) a;
  _2 = (int) b;
  D.3690 = .ADD_OVERFLOW (_1, _2);
  _3 = REALPART_EXPR <D.3690>;
  r = _3;
  _4 = IMAGPART_EXPR <D.3690>;
  _5 = (_Bool) _4;
  o = (int) _5;
  h (o);
  if (o == 0) goto <D.3691>; else goto <D.3692>;
  <D.3691>:
  g1 ();
  <D.3692>:
  r.8_6 = r;
  _7 = (int) r.8_6;
  h (_7);
  r = {CLOBBER(eol)};
  <D.3689>:
  <D.3687>:
  return;
}



;; Function e15 (e15, funcdef_no=6, decl_uid=3643, cgraph_uid=7, symbol_order=6)

void e15 (int a)
{
  int o;
  int r;
  complex int D.3697;

  if (a > 0) goto <D.3693>; else goto <D.3694>;
  <D.3693>:
  if (a <= 999) goto <D.3695>; else goto <D.3696>;
  <D.3695>:
  D.3697 = .ADD_OVERFLOW (a, 5);
  _1 = REALPART_EXPR <D.3697>;
  r = _1;
  _2 = IMAGPART_EXPR <D.3697>;
  _3 = (_Bool) _2;
  o = (int) _3;
  h (o);
  if (o != 0) goto <D.3698>; else goto <D.3699>;
  <D.3698>:
  g1 ();
  <D.3699>:
  r.9_4 = r;
  h (r.9_4);
  r.10_5 = r;
  if (r.10_5 > 1004) goto <D.3700>; else goto <D.3701>;
  <D.3700>:
  g1 ();
  <D.3701>:
  <D.3696>:
  <D.3694>:
  r = {CLOBBER(eol)};
  return;
}



;; Function e16 (e16, funcdef_no=7, decl_uid=3649, cgraph_uid=8, symbol_order=7)

void e16 (signed char a, signed char b)
{
  int o;
  int r;
  complex int D.3702;

  _1 = (int) a;
  _2 = (int) b;
  D.3702 = .MUL_OVERFLOW (_1, _2);
  _3 = REALPART_EXPR <D.3702>;
  r = _3;
  _4 = IMAGPART_EXPR <D.3702>;
  _5 = (_Bool) _4;
  o = (int) _5;
  h (o);
  if (o != 0) goto <D.3703>; else goto <D.3704>;
  <D.3703>:
  g1 ();
  <D.3704>:
  r.11_6 = r;
  if (r.11_6 > 16384) goto <D.3705>; else goto <D.3706>;
  <D.3705>:
  g1 ();
  <D.3706>:
  r = {CLOBBER(eol)};
  return;
}



;; Function e17 (e17, funcdef_no=8, decl_uid=3654, cgraph_uid=9, symbol_order=8)

void e17 (unsigned int x)
{
  unsigned int r;
  __complex__ unsigned int D.3709;

  if (x > 4294967290) goto <D.3707>; else goto <D.3708>;
  <D.3707>:
  D.3709 = .ADD_OVERFLOW (x, 1);
  _1 = REALPART_EXPR <D.3709>;
  r = _1;
  r.12_2 = r;
  r.13_3 = (int) r.12_2;
  h (r.13_3);
  r.14_4 = r;
  if (r.14_4 > 5) goto <D.3710>; else goto <D.3711>;
  <D.3710>:
  r.15_5 = r;
  if (r.15_5 <= 4294967290) goto <D.3712>; else goto <D.3713>;
  <D.3712>:
  g1 ();
  <D.3713>:
  <D.3711>:
  r = {CLOBBER(eol)};
  <D.3708>:
  return;
}



;; Function e18 (e18, funcdef_no=9, decl_uid=3659, cgraph_uid=10, symbol_order=9)

void e18 (int a, int b)
{
  int r;
  complex int D.3714;

  D.3714 = .MUL_OVERFLOW (a, b);
  _1 = REALPART_EXPR <D.3714>;
  r = _1;
  _2 = IMAGPART_EXPR <D.3714>;
  _3 = (_Bool) _2;
  if (_3 != 0) goto <D.3715>; else goto <D.3716>;
  <D.3715>:
  g1 ();
  <D.3716>:
  r = {CLOBBER(eol)};
  return;
}


