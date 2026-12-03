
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
  complex int D.4530;

  a.3_1 = (unsigned int) a;
  _2 = a.3_1 + 4294967295;
  if (_2 <= 98) goto <D.4526>; else goto <D.4527>;
  <D.4526>:
  b.4_3 = (unsigned int) b;
  _4 = b.4_3 + 4294967295;
  if (_4 <= 98) goto <D.4528>; else goto <D.4529>;
  <D.4528>:
  D.4530 = .SUB_OVERFLOW (a, b);
  _5 = REALPART_EXPR <D.4530>;
  r = _5;
  _6 = IMAGPART_EXPR <D.4530>;
  _7 = (_Bool) _6;
  o = (int) _7;
  h (o);
  if (o != 0) goto <D.4531>; else goto <D.4532>;
  <D.4531>:
  g1 ();
  <D.4532>:
  r.5_8 = r;
  h (r.5_8);
  r = {CLOBBER(eos)};
  <D.4529>:
  <D.4527>:
  return;
}



;; Function e12 (e12, funcdef_no=3, decl_uid=4484, cgraph_uid=4, symbol_order=3)

void e12 (unsigned char a, unsigned char b)
{
  int r;
  complex int D.4533;

  _1 = (int) a;
  _2 = (int) b;
  D.4533 = .MUL_OVERFLOW (_1, _2);
  _3 = REALPART_EXPR <D.4533>;
  r = _3;
  r.6_4 = r;
  h (r.6_4);
  r.7_5 = r;
  if (r.7_5 < 0) goto <D.4534>; else goto <D.4535>;
  <D.4534>:
  g1 ();
  <D.4535>:
  r = {CLOBBER(eos)};
  return;
}



;; Function e13 (e13, funcdef_no=4, decl_uid=4489, cgraph_uid=5, symbol_order=4)

void e13 (unsigned int a, unsigned int b)
{
  int o;
  unsigned int r;
  __complex__ unsigned int D.4536;

  D.4536 = .SUB_OVERFLOW (a, b);
  _1 = REALPART_EXPR <D.4536>;
  r = _1;
  _2 = IMAGPART_EXPR <D.4536>;
  _3 = (_Bool) _2;
  o = (int) _3;
  h (o);
  if (o != 0) goto <D.4537>; else goto <D.4538>;
  <D.4537>:
  g1 ();
  <D.4538>:
  r.8_4 = r;
  r.9_5 = (int) r.8_4;
  h (r.9_5);
  r = {CLOBBER(eos)};
  return;
}



;; Function e14 (e14, funcdef_no=5, decl_uid=4495, cgraph_uid=6, symbol_order=5)

void e14 (unsigned char a, unsigned char b)
{
  int o;
  unsigned char r;
  __complex__ unsigned char D.4541;

  _1 = a > 200;
  _2 = b > 200;
  _3 = _1 & _2;
  if (_3 != 0) goto <D.4539>; else goto <D.4540>;
  <D.4539>:
  _4 = (int) a;
  _5 = (int) b;
  D.4541 = .ADD_OVERFLOW (_4, _5);
  _6 = REALPART_EXPR <D.4541>;
  r = _6;
  _7 = IMAGPART_EXPR <D.4541>;
  _8 = (_Bool) _7;
  o = (int) _8;
  h (o);
  if (o == 0) goto <D.4542>; else goto <D.4543>;
  <D.4542>:
  g1 ();
  <D.4543>:
  r.10_9 = r;
  _10 = (int) r.10_9;
  h (_10);
  r = {CLOBBER(eos)};
  <D.4540>:
  return;
}



;; Function e15 (e15, funcdef_no=6, decl_uid=4500, cgraph_uid=7, symbol_order=6)

void e15 (int a)
{
  int o;
  int r;
  complex int D.4546;

  a.11_1 = (unsigned int) a;
  _2 = a.11_1 + 4294967295;
  if (_2 <= 998) goto <D.4544>; else goto <D.4545>;
  <D.4544>:
  D.4546 = .ADD_OVERFLOW (a, 5);
  _3 = REALPART_EXPR <D.4546>;
  r = _3;
  _4 = IMAGPART_EXPR <D.4546>;
  _5 = (_Bool) _4;
  o = (int) _5;
  h (o);
  if (o != 0) goto <D.4547>; else goto <D.4548>;
  <D.4547>:
  g1 ();
  <D.4548>:
  r.12_6 = r;
  h (r.12_6);
  r.13_7 = r;
  if (r.13_7 > 1004) goto <D.4549>; else goto <D.4550>;
  <D.4549>:
  g1 ();
  <D.4550>:
  <D.4545>:
  r = {CLOBBER(eos)};
  return;
}



;; Function e16 (e16, funcdef_no=7, decl_uid=4506, cgraph_uid=8, symbol_order=7)

void e16 (signed char a, signed char b)
{
  int o;
  int r;
  complex int D.4551;

  _1 = (int) a;
  _2 = (int) b;
  D.4551 = .MUL_OVERFLOW (_1, _2);
  _3 = REALPART_EXPR <D.4551>;
  r = _3;
  _4 = IMAGPART_EXPR <D.4551>;
  _5 = (_Bool) _4;
  o = (int) _5;
  h (o);
  if (o != 0) goto <D.4552>; else goto <D.4553>;
  <D.4552>:
  g1 ();
  <D.4553>:
  r.14_6 = r;
  if (r.14_6 > 16384) goto <D.4554>; else goto <D.4555>;
  <D.4554>:
  g1 ();
  <D.4555>:
  r = {CLOBBER(eos)};
  return;
}



;; Function e17 (e17, funcdef_no=8, decl_uid=4511, cgraph_uid=9, symbol_order=8)

void e17 (unsigned int x)
{
  unsigned int r;
  __complex__ unsigned int D.4558;

  if (x > 4294967290) goto <D.4556>; else goto <D.4557>;
  <D.4556>:
  D.4558 = .ADD_OVERFLOW (x, 1);
  _1 = REALPART_EXPR <D.4558>;
  r = _1;
  r.15_2 = r;
  r.16_3 = (int) r.15_2;
  h (r.16_3);
  r.17_4 = r;
  _5 = r.17_4 + 4294967290;
  if (_5 <= 4294967284) goto <D.4559>; else goto <D.4560>;
  <D.4559>:
  g1 ();
  <D.4560>:
  r = {CLOBBER(eos)};
  <D.4557>:
  return;
}



;; Function e18 (e18, funcdef_no=9, decl_uid=4516, cgraph_uid=10, symbol_order=9)

void e18 (int a, int b)
{
  int r;
  complex int D.4561;

  D.4561 = .MUL_OVERFLOW (a, b);
  _1 = REALPART_EXPR <D.4561>;
  r = _1;
  _2 = IMAGPART_EXPR <D.4561>;
  _3 = (_Bool) _2;
  if (_3 != 0) goto <D.4562>; else goto <D.4563>;
  <D.4562>:
  g1 ();
  <D.4563>:
  r = {CLOBBER(eos)};
  return;
}


