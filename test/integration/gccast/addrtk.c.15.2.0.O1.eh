
;; Function u1 (u1, funcdef_no=0, decl_uid=4464, cgraph_uid=1, symbol_order=0)

int u1 (int f)
{
  int * p;
  int a;
  int D.4521;

  a = 0;
  p = &a;
  if (f != 0) goto <D.4519>; else goto <D.4520>;
  <D.4519>:
  p = &a;
  <D.4520>:
  *p = 5;
  a.0_1 = a;
  g (a.0_1);
  D.4521 = *p;
  goto <D.4523>;
  <D.4523>:
  a = {CLOBBER(eos)};
  goto <D.4522>;
  <D.4522>:
  return D.4521;
}



;; Function u2 (u2, funcdef_no=1, decl_uid=4469, cgraph_uid=2, symbol_order=1)

int u2 (int f)
{
  int * p;
  int a;
  int D.4524;

  a = f;
  p = &a;
  _1 = *p;
  D.4524 = _1 + 1;
  goto <D.4526>;
  <D.4526>:
  a = {CLOBBER(eos)};
  goto <D.4525>;
  <D.4525>:
  return D.4524;
}



;; Function u3 (u3, funcdef_no=2, decl_uid=4474, cgraph_uid=3, symbol_order=2)

int u3 (int x)
{
  int * p;
  int D.4527;

  p = &x;
  _1 = *p;
  _2 = _1 + 1;
  *p = _2;
  D.4527 = x;
  goto <D.4528>;
  <D.4528>:
  return D.4527;
}



;; Function u4 (u4, funcdef_no=3, decl_uid=4478, cgraph_uid=4, symbol_order=3)

int u4 (int n)
{
  int i;
  int * ps;
  int s;
  int D.4529;

  s = 0;
  ps = &s;
  i = 0;
  goto <D.4486>;
  <D.4485>:
  _1 = *ps;
  _2 = i + _1;
  *ps = _2;
  g (i);
  i = i + 1;
  <D.4486>:
  if (i < n) goto <D.4485>; else goto <D.4483>;
  <D.4483>:
  D.4529 = s;
  goto <D.4531>;
  <D.4531>:
  s = {CLOBBER(eos)};
  goto <D.4530>;
  <D.4530>:
  return D.4529;
}



;; Function u5 (u5, funcdef_no=4, decl_uid=4492, cgraph_uid=5, symbol_order=4)

int u5 (int f, int i)
{
  int * q;
  int arr[4];
  int D.4532;

  q = &arr;
  *q = f;
  _1 = q + 4;
  _2 = f + 1;
  *_1 = _2;
  _3 = i & 1;
  D.4532 = arr[_3];
  goto <D.4534>;
  <D.4534>:
  arr = {CLOBBER(eos)};
  goto <D.4533>;
  <D.4533>:
  return D.4532;
}



;; Function u6 (u6, funcdef_no=5, decl_uid=4497, cgraph_uid=6, symbol_order=5)

int u6 (int f)
{
  char * c;
  int a;
  int D.4535;

  a = 0;
  c = &a;
  _1 = (char) f;
  *c = _1;
  D.4535 = a;
  goto <D.4537>;
  <D.4537>:
  a = {CLOBBER(eos)};
  goto <D.4536>;
  <D.4536>:
  return D.4535;
}



;; Function u7 (u7, funcdef_no=6, decl_uid=4505, cgraph_uid=8, symbol_order=7)

int u7 (int f)
{
  int a;
  int D.4538;

  a = f;
  gp = &a;
  D.4538 = a;
  goto <D.4540>;
  <D.4540>:
  a = {CLOBBER(eos)};
  goto <D.4539>;
  <D.4539>:
  return D.4538;
}



;; Function u8 (u8, funcdef_no=7, decl_uid=4509, cgraph_uid=9, symbol_order=8)

int u8 (int f)
{
  int * p;
  int a;
  int D.4541;

  a = f;
  p = &a;
  g2 (p);
  D.4541 = a;
  goto <D.4543>;
  <D.4543>:
  a = {CLOBBER(eos)};
  goto <D.4542>;
  <D.4542>:
  return D.4541;
}



;; Function u9 (u9, funcdef_no=8, decl_uid=4514, cgraph_uid=10, symbol_order=9)

int u9 (int f)
{
  char * c;
  int a;
  int D.4544;

  a = f;
  c = &a;
  _1 = *c;
  D.4544 = (int) _1;
  goto <D.4546>;
  <D.4546>:
  a = {CLOBBER(eos)};
  goto <D.4545>;
  <D.4545>:
  return D.4544;
}


