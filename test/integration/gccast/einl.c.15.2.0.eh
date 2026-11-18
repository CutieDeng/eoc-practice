
;; Function plain (plain, funcdef_no=3, decl_uid=4485, cgraph_uid=4, symbol_order=3)

int plain (int x)
{
  int D.4540;

  D.4540 = x * 3;
  goto <D.4541>;
  <D.4541>:
  return D.4540;
}



;; Function note (note, funcdef_no=7, decl_uid=4505, cgraph_uid=8, symbol_order=7)

void note (int x)
{
  gsink = x;
  return;
}



;; Function f_err (f_err, funcdef_no=9, decl_uid=4512, cgraph_uid=10, symbol_order=9)

char * f_err (int e)
{
  char b[64];
  char * D.4542;

  _1 = mk_err (&b, 64, e);
  D.4542 = use (_1, 0B);
  goto <D.4544>;
  <D.4544>:
  b = {CLOBBER(eos)};
  goto <D.4543>;
  <D.4543>:
  return D.4542;
}



;; Function mk_err (mk_err, funcdef_no=0, decl_uid=4476, cgraph_uid=1, symbol_order=0)

char * mk_err (char * buf, long unsigned int size, int e)
{
  char * D.4545;

  ext (e, buf, size);
  D.4545 = buf;
  goto <D.4546>;
  <D.4546>:
  return D.4545;
}



;; Function f_ts (f_ts, funcdef_no=10, decl_uid=4516, cgraph_uid=11, symbol_order=10)

int f_ts ()
{
  int D.4547;

  gx.0_1 = gx;
  D.4547 = grow7 (gx.0_1);
  goto <D.4548>;
  <D.4548>:
  return D.4547;
}



;; Function grow7 (grow7, funcdef_no=1, decl_uid=4479, cgraph_uid=2, symbol_order=1)

int grow7 (int a)
{
  int D.4552;

  if (a == -1) goto <D.4549>; else goto <D.4550>;
  <D.4549>:
  g1 = a;
  goto <D.4551>;
  <D.4550>:
  _1 = a + 1;
  g2 = _1;
  _2 = a ^ 5;
  g3 = _2;
  <D.4551>:
  _3 = a * 3;
  _4 = a >> 1;
  D.4552 = _3 + _4;
  goto <D.4553>;
  <D.4553>:
  return D.4552;
}



;; Function f_add (f_add, funcdef_no=11, decl_uid=4519, cgraph_uid=12, symbol_order=11)

int f_add (int x)
{
  int D.4554;

  _1 = add1 (x);
  _2 = plain (x);
  D.4554 = _1 + _2;
  goto <D.4555>;
  <D.4555>:
  return D.4554;
}



;; Function add1 (add1, funcdef_no=2, decl_uid=4482, cgraph_uid=3, symbol_order=2)

int add1 (int x)
{
  int D.4556;

  D.4556 = x + 1;
  goto <D.4557>;
  <D.4557>:
  return D.4556;
}



;; Function f_big (f_big, funcdef_no=12, decl_uid=4523, cgraph_uid=13, symbol_order=12)

int f_big (int * p, int n)
{
  int D.4558;

  _1 = big (p, n);
  D.4558 = _1 + 1;
  goto <D.4559>;
  <D.4559>:
  return D.4558;
}



;; Function big (big, funcdef_no=4, decl_uid=4489, cgraph_uid=5, symbol_order=4)

int big (int * p, int n)
{
  int i;
  int s;
  int D.4560;

  s = 0;
  i = 0;
  goto <D.4496>;
  <D.4495>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = p + _2;
  _4 = *_3;
  _5 = (long unsigned int) i;
  _6 = _5 * 4;
  _7 = p + _6;
  _8 = *_7;
  _9 = _4 * _8;
  _10 = (long unsigned int) i;
  _11 = _10 * 4;
  _12 = p + _11;
  _13 = *_12;
  _14 = _9 + _13;
  s = s + _14;
  i = i + 1;
  <D.4496>:
  if (i < n) goto <D.4495>; else goto <D.4493>;
  <D.4493>:
  D.4560 = s;
  goto <D.4561>;
  <D.4561>:
  return D.4560;
}



;; Function f_big2 (f_big2, funcdef_no=13, decl_uid=4527, cgraph_uid=14, symbol_order=13)

int f_big2 (int * p, int n)
{
  int D.4562;

  if (n > 8) goto <D.4563>; else goto <D.4564>;
  <D.4563>:
  _1 = n + -1;
  D.4562 = big (p, _1);
  goto <D.4565>;
  <D.4564>:
  D.4562 = n;
  <D.4565>:
  goto <D.4566>;
  <D.4566>:
  return D.4562;
}



;; Function f_twice (f_twice, funcdef_no=14, decl_uid=4530, cgraph_uid=15, symbol_order=14)

int f_twice (int x)
{
  int D.4567;

  _1 = twice (x);
  D.4567 = _1 * 2;
  goto <D.4568>;
  <D.4568>:
  return D.4567;
}



;; Function twice (twice, funcdef_no=5, decl_uid=4498, cgraph_uid=6, symbol_order=5)

int twice (int x)
{
  int D.4569;

  _1 = add1 (x);
  D.4569 = add1 (_1);
  goto <D.4570>;
  <D.4570>:
  return D.4569;
}



;; Function f_put (f_put, funcdef_no=15, decl_uid=4534, cgraph_uid=16, symbol_order=15)

void f_put (int * p, int n)
{
  put (p, n);
  _1 = p + 4;
  _2 = n + 1;
  put (_1, _2);
  return;
}



;; Function put (put, funcdef_no=6, decl_uid=4502, cgraph_uid=7, symbol_order=6)

void put (int * p, int v)
{
  *p = v;
  return;
}



;; Function f_logged (f_logged, funcdef_no=16, decl_uid=4537, cgraph_uid=17, symbol_order=16)

int f_logged ()
{
  int D.4571;

  gx.1_1 = gx;
  D.4571 = logged (gx.1_1, 3);
  goto <D.4572>;
  <D.4572>:
  return D.4571;
}



;; Function logged (logged, funcdef_no=8, decl_uid=4509, cgraph_uid=9, symbol_order=8)

int logged (int x, int y)
{
  int D.4573;

  note (x);
  _1 = x * y;
  _2 = x + _1;
  _3 = _2 - y;
  _4 = x >> 3;
  _5 = _3 ^ _4;
  _6 = y & x;
  D.4573 = _5 + _6;
  goto <D.4574>;
  <D.4574>:
  return D.4573;
}


