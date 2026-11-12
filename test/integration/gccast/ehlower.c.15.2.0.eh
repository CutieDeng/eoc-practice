
;; Function e1 (e1, funcdef_no=0, decl_uid=4472, cgraph_uid=1, symbol_order=0)

int e1 (int f)
{
  int a;
  int D.4513;

  a = f;
  g (&a);
  D.4513 = a;
  goto <D.4515>;
  <D.4515>:
  a = {CLOBBER(eos)};
  goto <D.4514>;
  <D.4514>:
  return D.4513;
}



;; Function e2 (e2, funcdef_no=1, decl_uid=4476, cgraph_uid=2, symbol_order=1)

void e2 (int f)
{
  int a;

  a = f;
  g (&a);
  a = {CLOBBER(eos)};
  return;
}



;; Function e3 (e3, funcdef_no=2, decl_uid=4480, cgraph_uid=3, symbol_order=2)

int e3 (int f)
{
  int a;
  int D.4518;

  a = f;
  _1 = g (&a);
  if (_1 != 0) goto <D.4516>; else goto <D.4517>;
  <D.4516>:
  D.4518 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4520>;
  <D.4517>:
  D.4518 = a;
  goto <D.4520>;
  <D.4520>:
  a = {CLOBBER(eos)};
  goto <D.4519>;
  <D.4519>:
  return D.4518;
}



;; Function e4 (e4, funcdef_no=3, decl_uid=4484, cgraph_uid=4, symbol_order=3)

int e4 (int n)
{
  int a;
  int i;
  int s;
  int D.4525;

  s = 0;
  i = 0;
  goto <D.4492>;
  <D.4491>:
  a = i;
  _1 = g (&a);
  if (_1 != 0) goto <D.4521>; else goto <D.4522>;
  <D.4521>:
  goto <D.4528>;
  <D.4522>:
  a.0_2 = a;
  if (a.0_2 != 0) goto <D.4523>; else goto <D.4524>;
  <D.4523>:
  // predicted unlikely by continue predictor.
  goto <D.4529>;
  <D.4524>:
  a.1_3 = a;
  s = s + a.1_3;
  a = {CLOBBER(eos)};
  goto <D.4527>;
  <D.4528>:
  a = {CLOBBER(eos)};
  goto <D.4489>;
  <D.4529>:
  a = {CLOBBER(eos)};
  goto <D.4490>;
  <D.4527>:
  <D.4490>:
  i = i + 1;
  <D.4492>:
  if (i < n) goto <D.4491>; else goto <D.4489>;
  <D.4489>:
  D.4525 = s;
  goto <D.4526>;
  <D.4526>:
  return D.4525;
}



;; Function e5 (e5, funcdef_no=4, decl_uid=4494, cgraph_uid=5, symbol_order=4)

int e5 (int f)
{
  int b;
  int a;
  int D.4532;

  a = f;
  g (&a);
  a.2_1 = a;
  b = a.2_1;
  g (&b);
  b.3_2 = b;
  if (b.3_2 != 0) goto <D.4530>; else goto <D.4531>;
  <D.4530>:
  D.4532 = b;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4535>;
  <D.4531>:
  b = {CLOBBER(eos)};
  goto <D.4534>;
  <D.4535>:
  b = {CLOBBER(eos)};
  goto <D.4536>;
  <D.4534>:
  D.4532 = a;
  goto <D.4536>;
  <D.4536>:
  a = {CLOBBER(eos)};
  goto <D.4533>;
  <D.4533>:
  return D.4532;
}



;; Function e6 (e6, funcdef_no=5, decl_uid=4499, cgraph_uid=6, symbol_order=5)

void e6 (int f)
{
  int a;

  if (f != 0) goto <D.4537>; else goto <D.4538>;
  <D.4537>:
  a = f;
  g (&a);
  stop ();
  <D.4538>:
  h (f);
  return;
}



;; Function e7 (e7, funcdef_no=6, decl_uid=4503, cgraph_uid=7, symbol_order=6)

int e7 (int n)
{
  int a;
  int i;
  int s;
  int D.4543;

  s = 0;
  i = 0;
  goto <D.4511>;
  <D.4510>:
  a = i;
  _1 = g (&a);
  if (_1 != 0) goto <D.4539>; else goto <D.4540>;
  <D.4539>:
  goto <D.4546>;
  <D.4540>:
  a.4_2 = a;
  if (a.4_2 > 5) goto <D.4541>; else goto <D.4542>;
  <D.4541>:
  goto <D.4546>;
  <D.4542>:
  a.5_3 = a;
  s = s + a.5_3;
  a = {CLOBBER(eos)};
  goto <D.4545>;
  <D.4546>:
  a = {CLOBBER(eos)};
  goto <D.4508>;
  <D.4545>:
  i = i + 1;
  <D.4511>:
  if (i < n) goto <D.4510>; else goto <D.4508>;
  <D.4508>:
  D.4543 = s;
  goto <D.4544>;
  <D.4544>:
  return D.4543;
}


