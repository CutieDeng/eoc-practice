
;; Function e1 (e1, funcdef_no=0, decl_uid=3607, cgraph_uid=1, symbol_order=0)

unsigned int e1 (unsigned int * a)
{
  unsigned int D.3667;

  _1 = a + 16;
  g (_1);
  D.3667 = *a;
  goto <D.3668>;
  <D.3668>:
  return D.3667;
}



;; Function e2 (e2, funcdef_no=1, decl_uid=3611, cgraph_uid=2, symbol_order=1)

unsigned int * e2 (unsigned int * a, int f)
{
  unsigned int * p;
  unsigned int * D.3671;

  p = a + 16;
  if (f != 0) goto <D.3669>; else goto <D.3670>;
  <D.3669>:
  p = a + 32;
  <D.3670>:
  g (p);
  D.3671 = p;
  goto <D.3672>;
  <D.3672>:
  return D.3671;
}



;; Function e3 (e3, funcdef_no=2, decl_uid=3617, cgraph_uid=3, symbol_order=2)

unsigned int e3 (unsigned int * a, unsigned int * b, int n)
{
  int i;
  unsigned int u;
  unsigned int s;
  unsigned int D.3673;

  s = 0;
  u = 1;
  i = 0;
  goto <D.3625>;
  <D.3624>:
  _1 = s + u;
  _2 = (long unsigned int) i;
  _3 = _2 * 4;
  _4 = a + _3;
  _5 = *_4;
  _6 = _1 + _5;
  _7 = (long unsigned int) i;
  _8 = _7 * 4;
  _9 = b + _8;
  _10 = *_9;
  _11 = _6 + _10;
  _12 = (sizetype) i;
  _13 = _12 + 1;
  _14 = _13 * 4;
  _15 = a + _14;
  _16 = *_15;
  _17 = _11 + _16;
  _18 = (sizetype) i;
  _19 = _18 + 1;
  _20 = _19 * 4;
  _21 = b + _20;
  _22 = *_21;
  s = _17 + _22;
  u = u * 3;
  i = i + 1;
  <D.3625>:
  if (i < n) goto <D.3624>; else goto <D.3622>;
  <D.3622>:
  D.3673 = s;
  goto <D.3674>;
  <D.3674>:
  return D.3673;
}



;; Function e4 (e4, funcdef_no=3, decl_uid=3628, cgraph_uid=4, symbol_order=3)

unsigned int * e4 (unsigned int * a, int n)
{
  int i;
  unsigned int * p;
  unsigned int * D.3675;

  p = a + 8;
  i = 0;
  goto <D.3635>;
  <D.3634>:
  g (p);
  i = i + 1;
  <D.3635>:
  if (i < n) goto <D.3634>; else goto <D.3632>;
  <D.3632>:
  D.3675 = p;
  goto <D.3676>;
  <D.3676>:
  return D.3675;
}



;; Function e9 (e9, funcdef_no=4, decl_uid=3639, cgraph_uid=5, symbol_order=4)

void e9 (unsigned int * a, int f, int n)
{
  unsigned int * p;
  int i;
  unsigned int * iftmp.0;

  i = 0;
  goto <D.3646>;
  <D.3645>:
  if (f != 0) goto <D.3678>; else goto <D.3679>;
  <D.3678>:
  iftmp.0 = a + 16;
  goto <D.3680>;
  <D.3679>:
  iftmp.0 = a + 32;
  <D.3680>:
  p = iftmp.0;
  if (p == 0B) goto <D.3681>; else goto <D.3682>;
  <D.3681>:
  g (a);
  <D.3682>:
  g (p);
  i = i + 1;
  <D.3646>:
  if (i < n) goto <D.3645>; else goto <D.3643>;
  <D.3643>:
  return;
}



;; Function e12 (e12, funcdef_no=5, decl_uid=3648, cgraph_uid=6, symbol_order=5)

void e12 (unsigned int * * b)
{
  unsigned int * p;
  int i;

  i = 0;
  goto <D.3655>;
  <D.3654>:
  _1 = (long unsigned int) i;
  _2 = _1 * 8;
  _3 = b + _2;
  _4 = *_3;
  p = _4 + 16;
  if (p == 0B) goto <D.3683>; else goto <D.3684>;
  <D.3683>:
  _5 = *b;
  g (_5);
  <D.3684>:
  g (p);
  i = i + 1;
  <D.3655>:
  if (i <= 1) goto <D.3654>; else goto <D.3652>;
  <D.3652>:
  return;
}



;; Function e13 (e13, funcdef_no=6, decl_uid=3658, cgraph_uid=7, symbol_order=6)

void e13 (unsigned int * * b, int f)
{
  unsigned int * p;
  int i;
  unsigned int * iftmp.1;

  i = 0;
  goto <D.3665>;
  <D.3664>:
  if (f != 0) goto <D.3686>; else goto <D.3687>;
  <D.3686>:
  _1 = (long unsigned int) i;
  _2 = _1 * 8;
  _3 = b + _2;
  _4 = *_3;
  iftmp.1 = _4 + 16;
  goto <D.3688>;
  <D.3687>:
  _5 = (long unsigned int) i;
  _6 = _5 * 8;
  _7 = b + _6;
  _8 = *_7;
  iftmp.1 = _8 + 32;
  <D.3688>:
  p = iftmp.1;
  if (p == 0B) goto <D.3689>; else goto <D.3690>;
  <D.3689>:
  _9 = *b;
  g (_9);
  <D.3690>:
  g (p);
  i = i + 1;
  <D.3665>:
  if (i <= 1) goto <D.3664>; else goto <D.3662>;
  <D.3662>:
  return;
}


