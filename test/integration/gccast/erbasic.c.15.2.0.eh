
;; Function e1 (e1, funcdef_no=0, decl_uid=4471, cgraph_uid=1, symbol_order=0)

void e1 (int x)
{
  int t;

  t = x * x;
  h (t);
  if (t < 0) goto <D.4545>; else goto <D.4546>;
  <D.4545>:
  g1 ();
  <D.4546>:
  return;
}



;; Function e1b (e1b, funcdef_no=1, decl_uid=4475, cgraph_uid=2, symbol_order=1)

void e1b (int x)
{
  int t;

  t = x * x;
  h (t);
  if (t > 5) goto <D.4547>; else goto <D.4548>;
  <D.4547>:
  h (1);
  if (t < 0) goto <D.4549>; else goto <D.4550>;
  <D.4549>:
  g1 ();
  <D.4550>:
  <D.4548>:
  return;
}



;; Function e4 (e4, funcdef_no=2, decl_uid=4479, cgraph_uid=3, symbol_order=2)

void e4 (struct S * s)
{
  int * p;

  p = &s->f;
  hp (p);
  if (p == 0B) goto <D.4551>; else goto <D.4552>;
  <D.4551>:
  g1 ();
  <D.4552>:
  return;
}



;; Function e6 (e6, funcdef_no=3, decl_uid=4483, cgraph_uid=4, symbol_order=3)

void e6 (unsigned int x)
{
  int t;

  if (x <= 15) goto <D.4553>; else goto <D.4554>;
  <D.4553>:
  t = __builtin_popcount (x);
  h (t);
  if (t > 4) goto <D.4555>; else goto <D.4556>;
  <D.4555>:
  g1 ();
  <D.4556>:
  <D.4554>:
  return;
}



;; Function e8 (e8, funcdef_no=4, decl_uid=4487, cgraph_uid=5, symbol_order=4)

void e8 (_Bool * p)
{
  int t;

  _1 = *p;
  t = (int) _1;
  h (t);
  if (t > 1) goto <D.4557>; else goto <D.4558>;
  <D.4557>:
  g1 ();
  <D.4558>:
  return;
}



;; Function e13 (e13, funcdef_no=5, decl_uid=4492, cgraph_uid=6, symbol_order=5)

void e13 (int x, int y)
{
  int t;

  if (x >= 0) goto <D.4559>; else goto <D.4560>;
  <D.4559>:
  if (y > 0) goto <D.4561>; else goto <D.4562>;
  <D.4561>:
  t = x / y;
  h (t);
  if (t < 0) goto <D.4563>; else goto <D.4564>;
  <D.4563>:
  g1 ();
  <D.4564>:
  <D.4562>:
  <D.4560>:
  return;
}



;; Function e14 (e14, funcdef_no=6, decl_uid=4496, cgraph_uid=7, symbol_order=6)

void e14 (int x)
{
  int t;

  t = ABS_EXPR <x>;
  h (t);
  if (t < 0) goto <D.4565>; else goto <D.4566>;
  <D.4565>:
  g1 ();
  <D.4566>:
  return;
}



;; Function e15 (e15, funcdef_no=7, decl_uid=4501, cgraph_uid=8, symbol_order=7)

void e15 (int x, int c)
{
  int t;

  t = x * x;
  h (t);
  if (c != 0) goto <D.4567>; else goto <D.4568>;
  <D.4567>:
  h (2);
  <D.4568>:
  if (t < 0) goto <D.4569>; else goto <D.4570>;
  <D.4569>:
  g1 ();
  <D.4570>:
  return;
}



;; Function e16 (e16, funcdef_no=8, decl_uid=4507, cgraph_uid=9, symbol_order=8)

void e16 (int x, int y, int c)
{
  int u;
  int t;

  t = x * x;
  u = t + 4;
  h (u);
  if (c != 0) goto <D.4571>; else goto <D.4572>;
  <D.4571>:
  h (2);
  <D.4572>:
  if (u < 0) goto <D.4573>; else goto <D.4574>;
  <D.4573>:
  g1 ();
  <D.4574>:
  return;
}



;; Function e17 (e17, funcdef_no=9, decl_uid=4513, cgraph_uid=10, symbol_order=9)

void e17 (int x, int y)
{
  int t;

  t = x * y;
  h (t);
  if (t < 0) goto <D.4575>; else goto <D.4576>;
  <D.4575>:
  g1 ();
  <D.4576>:
  return;
}



;; Function e18 (e18, funcdef_no=10, decl_uid=4518, cgraph_uid=11, symbol_order=10)

void e18 (int x, int y)
{
  int t;

  t = x * x;
  h (t);
  if (y < 0) goto <D.4577>; else goto <D.4578>;
  <D.4577>:
  h (1);
  if (t < y) goto <D.4579>; else goto <D.4580>;
  <D.4579>:
  g1 ();
  <D.4580>:
  <D.4578>:
  return;
}



;; Function e19 (e19, funcdef_no=11, decl_uid=4522, cgraph_uid=12, symbol_order=11)

void e19 (int x)
{
  int t;

  _1 = x & 255;
  _2 = x & 255;
  t = _1 * _2;
  h (t);
  if (t > 65025) goto <D.4581>; else goto <D.4582>;
  <D.4581>:
  g1 ();
  <D.4582>:
  return;
}



;; Function e20 (e20, funcdef_no=12, decl_uid=4526, cgraph_uid=13, symbol_order=12)

void e20 (int x)
{
  int t;

  t = x * x;
  h (t);
  if (t == -1) goto <D.4583>; else goto <D.4584>;
  <D.4583>:
  g1 ();
  <D.4584>:
  return;
}



;; Function e21 (e21, funcdef_no=13, decl_uid=4530, cgraph_uid=14, symbol_order=13)

void e21 (int x)
{
  int t;

  t = ABS_EXPR <x>;
  h (t);
  if (t >= 0) goto <D.4585>; else goto <D.4586>;
  <D.4585>:
  h (3);
  goto <D.4587>;
  <D.4586>:
  g1 ();
  <D.4587>:
  return;
}



;; Function e22 (e22, funcdef_no=14, decl_uid=4536, cgraph_uid=15, symbol_order=14)

void e22 (int x, int y, int c)
{
  int t;

  t = x * x;
  h (t);
  if (c != 0) goto <D.4588>; else goto <D.4589>;
  <D.4588>:
  h (2);
  <D.4589>:
  if (y < -3) goto <D.4590>; else goto <D.4591>;
  <D.4590>:
  h (1);
  if (t <= y) goto <D.4592>; else goto <D.4593>;
  <D.4592>:
  g1 ();
  <D.4593>:
  <D.4591>:
  return;
}



;; Function e23 (e23, funcdef_no=15, decl_uid=4541, cgraph_uid=16, symbol_order=15)

void e23 (int x, int y)
{
  int t;

  _1 = x & 32767;
  _2 = y & 32767;
  t = _1 * _2;
  h (t);
  if (y < 0) goto <D.4594>; else goto <D.4595>;
  <D.4594>:
  h (1);
  if (t < y) goto <D.4596>; else goto <D.4597>;
  <D.4596>:
  g1 ();
  <D.4597>:
  <D.4595>:
  return;
}


