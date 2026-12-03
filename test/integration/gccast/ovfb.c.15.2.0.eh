
;; Function e2 (e2, funcdef_no=0, decl_uid=4467, cgraph_uid=1, symbol_order=0)

void e2 (unsigned char a, unsigned char b)
{
  int o;
  int r;
  complex int D.4520;

  _1 = (int) a;
  _2 = (int) b;
  D.4520 = .ADD_OVERFLOW (_1, _2);
  _3 = REALPART_EXPR <D.4520>;
  r = _3;
  _4 = IMAGPART_EXPR <D.4520>;
  _5 = (_Bool) _4;
  o = (int) _5;
  h (o);
  if (o != 0) goto <D.4521>; else goto <D.4522>;
  <D.4521>:
  g1 ();
  <D.4522>:
  r.0_6 = r;
  h (r.0_6);
  r = {CLOBBER(eos)};
  return;
}



;; Function e3 (e3, funcdef_no=1, decl_uid=4473, cgraph_uid=2, symbol_order=1)

void e3 (unsigned char a, unsigned char b)
{
  int r;
  complex int D.4523;

  _1 = (int) a;
  _2 = (int) b;
  D.4523 = .ADD_OVERFLOW (_1, _2);
  _3 = REALPART_EXPR <D.4523>;
  r = _3;
  r.1_4 = r;
  h (r.1_4);
  r.2_5 = r;
  if (r.2_5 > 510) goto <D.4524>; else goto <D.4525>;
  <D.4524>:
  g1 ();
  <D.4525>:
  r = {CLOBBER(eos)};
  return;
}



;; Function e11 (e11, funcdef_no=2, decl_uid=4478, cgraph_uid=3, symbol_order=2)

void e11 (int a, int b)
{
  int o;
  int r;
  complex int D.4534;

  if (a > 0) goto <D.4526>; else goto <D.4527>;
  <D.4526>:
  if (a <= 99) goto <D.4528>; else goto <D.4529>;
  <D.4528>:
  if (b > 0) goto <D.4530>; else goto <D.4531>;
  <D.4530>:
  if (b <= 99) goto <D.4532>; else goto <D.4533>;
  <D.4532>:
  D.4534 = .SUB_OVERFLOW (a, b);
  _1 = REALPART_EXPR <D.4534>;
  r = _1;
  _2 = IMAGPART_EXPR <D.4534>;
  _3 = (_Bool) _2;
  o = (int) _3;
  h (o);
  if (o != 0) goto <D.4535>; else goto <D.4536>;
  <D.4535>:
  g1 ();
  <D.4536>:
  r.3_4 = r;
  h (r.3_4);
  r = {CLOBBER(eos)};
  <D.4533>:
  <D.4531>:
  <D.4529>:
  <D.4527>:
  return;
}



;; Function e12 (e12, funcdef_no=3, decl_uid=4484, cgraph_uid=4, symbol_order=3)

void e12 (unsigned char a, unsigned char b)
{
  int r;
  complex int D.4537;

  _1 = (int) a;
  _2 = (int) b;
  D.4537 = .MUL_OVERFLOW (_1, _2);
  _3 = REALPART_EXPR <D.4537>;
  r = _3;
  r.4_4 = r;
  h (r.4_4);
  r.5_5 = r;
  if (r.5_5 < 0) goto <D.4538>; else goto <D.4539>;
  <D.4538>:
  g1 ();
  <D.4539>:
  r = {CLOBBER(eos)};
  return;
}



;; Function e13 (e13, funcdef_no=4, decl_uid=4489, cgraph_uid=5, symbol_order=4)

void e13 (unsigned int a, unsigned int b)
{
  int o;
  unsigned int r;
  __complex__ unsigned int D.4540;

  D.4540 = .SUB_OVERFLOW (a, b);
  _1 = REALPART_EXPR <D.4540>;
  r = _1;
  _2 = IMAGPART_EXPR <D.4540>;
  _3 = (_Bool) _2;
  o = (int) _3;
  h (o);
  if (o != 0) goto <D.4541>; else goto <D.4542>;
  <D.4541>:
  g1 ();
  <D.4542>:
  r.6_4 = r;
  r.7_5 = (int) r.6_4;
  h (r.7_5);
  r = {CLOBBER(eos)};
  return;
}



;; Function e14 (e14, funcdef_no=5, decl_uid=4495, cgraph_uid=6, symbol_order=5)

void e14 (unsigned char a, unsigned char b)
{
  int o;
  unsigned char r;
  __complex__ unsigned char D.4547;

  if (a > 200) goto <D.4543>; else goto <D.4544>;
  <D.4543>:
  if (b > 200) goto <D.4545>; else goto <D.4546>;
  <D.4545>:
  _1 = (int) a;
  _2 = (int) b;
  D.4547 = .ADD_OVERFLOW (_1, _2);
  _3 = REALPART_EXPR <D.4547>;
  r = _3;
  _4 = IMAGPART_EXPR <D.4547>;
  _5 = (_Bool) _4;
  o = (int) _5;
  h (o);
  if (o == 0) goto <D.4548>; else goto <D.4549>;
  <D.4548>:
  g1 ();
  <D.4549>:
  r.8_6 = r;
  _7 = (int) r.8_6;
  h (_7);
  r = {CLOBBER(eos)};
  <D.4546>:
  <D.4544>:
  return;
}



;; Function e15 (e15, funcdef_no=6, decl_uid=4500, cgraph_uid=7, symbol_order=6)

void e15 (int a)
{
  int o;
  int r;
  complex int D.4554;

  if (a > 0) goto <D.4550>; else goto <D.4551>;
  <D.4550>:
  if (a <= 999) goto <D.4552>; else goto <D.4553>;
  <D.4552>:
  D.4554 = .ADD_OVERFLOW (a, 5);
  _1 = REALPART_EXPR <D.4554>;
  r = _1;
  _2 = IMAGPART_EXPR <D.4554>;
  _3 = (_Bool) _2;
  o = (int) _3;
  h (o);
  if (o != 0) goto <D.4555>; else goto <D.4556>;
  <D.4555>:
  g1 ();
  <D.4556>:
  r.9_4 = r;
  h (r.9_4);
  r.10_5 = r;
  if (r.10_5 > 1004) goto <D.4557>; else goto <D.4558>;
  <D.4557>:
  g1 ();
  <D.4558>:
  <D.4553>:
  <D.4551>:
  r = {CLOBBER(eos)};
  return;
}



;; Function e16 (e16, funcdef_no=7, decl_uid=4506, cgraph_uid=8, symbol_order=7)

void e16 (signed char a, signed char b)
{
  int o;
  int r;
  complex int D.4559;

  _1 = (int) a;
  _2 = (int) b;
  D.4559 = .MUL_OVERFLOW (_1, _2);
  _3 = REALPART_EXPR <D.4559>;
  r = _3;
  _4 = IMAGPART_EXPR <D.4559>;
  _5 = (_Bool) _4;
  o = (int) _5;
  h (o);
  if (o != 0) goto <D.4560>; else goto <D.4561>;
  <D.4560>:
  g1 ();
  <D.4561>:
  r.11_6 = r;
  if (r.11_6 > 16384) goto <D.4562>; else goto <D.4563>;
  <D.4562>:
  g1 ();
  <D.4563>:
  r = {CLOBBER(eos)};
  return;
}



;; Function e17 (e17, funcdef_no=8, decl_uid=4511, cgraph_uid=9, symbol_order=8)

void e17 (unsigned int x)
{
  unsigned int r;
  __complex__ unsigned int D.4566;

  if (x > 4294967290) goto <D.4564>; else goto <D.4565>;
  <D.4564>:
  D.4566 = .ADD_OVERFLOW (x, 1);
  _1 = REALPART_EXPR <D.4566>;
  r = _1;
  r.12_2 = r;
  r.13_3 = (int) r.12_2;
  h (r.13_3);
  r.14_4 = r;
  if (r.14_4 > 5) goto <D.4567>; else goto <D.4568>;
  <D.4567>:
  r.15_5 = r;
  if (r.15_5 <= 4294967290) goto <D.4569>; else goto <D.4570>;
  <D.4569>:
  g1 ();
  <D.4570>:
  <D.4568>:
  r = {CLOBBER(eos)};
  <D.4565>:
  return;
}



;; Function e18 (e18, funcdef_no=9, decl_uid=4516, cgraph_uid=10, symbol_order=9)

void e18 (int a, int b)
{
  int r;
  complex int D.4571;

  D.4571 = .MUL_OVERFLOW (a, b);
  _1 = REALPART_EXPR <D.4571>;
  r = _1;
  _2 = IMAGPART_EXPR <D.4571>;
  _3 = (_Bool) _2;
  if (_3 != 0) goto <D.4572>; else goto <D.4573>;
  <D.4572>:
  g1 ();
  <D.4573>:
  r = {CLOBBER(eos)};
  return;
}


