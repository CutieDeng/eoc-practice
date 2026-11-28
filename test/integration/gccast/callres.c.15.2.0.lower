
;; Function f1 (f1, funcdef_no=0, decl_uid=4462, cgraph_uid=1, symbol_order=0)

int f1 (unsigned int x)
{
  int D.4503;

  D.4503 = __builtin_parity (x);
  goto <D.4504>;
  <D.4504>:
  return D.4503;
}



;; Function f3 (f3, funcdef_no=1, decl_uid=4465, cgraph_uid=2, symbol_order=1)

int f3 (unsigned int x)
{
  int D.4505;

  _1 = x == 0;
  D.4505 = (int) _1;
  goto <D.4506>;
  <D.4506>:
  return D.4505;
}



;; Function f4 (f4, funcdef_no=2, decl_uid=4468, cgraph_uid=3, symbol_order=2)

int f4 (unsigned int x)
{
  int D.4507;

  _1 = x | 1;
  D.4507 = __builtin_ctz (_1);
  goto <D.4508>;
  <D.4508>:
  return D.4507;
}



;; Function f5 (f5, funcdef_no=3, decl_uid=4471, cgraph_uid=4, symbol_order=3)

unsigned int f5 (unsigned int x)
{
  unsigned int D.4509;

  _1 = __builtin_bswap32 (x);
  D.4509 = __builtin_bswap32 (_1);
  goto <D.4510>;
  <D.4510>:
  return D.4509;
}



;; Function f6 (f6, funcdef_no=4, decl_uid=4474, cgraph_uid=5, symbol_order=4)

int f6 (unsigned int x)
{
  int D.4511;

  _1 = ~x;
  D.4511 = __builtin_parity (_1);
  goto <D.4512>;
  <D.4512>:
  return D.4511;
}



;; Function f7 (f7, funcdef_no=5, decl_uid=4477, cgraph_uid=6, symbol_order=5)

int f7 (short unsigned int s)
{
  int D.4513;

  _1 = (unsigned int) s;
  D.4513 = __builtin_clz (_1);
  goto <D.4514>;
  <D.4514>:
  return D.4513;
}



;; Function f8 (f8, funcdef_no=6, decl_uid=4480, cgraph_uid=7, symbol_order=6)

int f8 (int x)
{
  int D.4515;

  _1 = x == 0;
  D.4515 = (int) _1;
  goto <D.4516>;
  <D.4516>:
  return D.4515;
}



;; Function f9 (f9, funcdef_no=7, decl_uid=4483, cgraph_uid=8, symbol_order=7)

int f9 (long unsigned int x)
{
  int D.4517;

  _1 = x & 255;
  D.4517 = __builtin_popcountl (_1);
  goto <D.4518>;
  <D.4518>:
  return D.4517;
}



;; Function f12 (f12, funcdef_no=8, decl_uid=4486, cgraph_uid=9, symbol_order=8)

int f12 (unsigned int x)
{
  int t;
  int D.4519;

  t = __builtin_popcount (x);
  D.4519 = t & 1;
  goto <D.4520>;
  <D.4520>:
  return D.4519;
}



;; Function f13 (f13, funcdef_no=9, decl_uid=4490, cgraph_uid=10, symbol_order=9)

int f13 (unsigned int x)
{
  unsigned int y;
  int t;
  int D.4521;

  t = __builtin_parity (x);
  y = ~x;
  _1 = __builtin_parity (y);
  D.4521 = t + _1;
  goto <D.4522>;
  <D.4522>:
  return D.4521;
}



;; Function f14 (f14, funcdef_no=10, decl_uid=4495, cgraph_uid=11, symbol_order=10)

int f14 (unsigned int x)
{
  int c;
  int D.4525;

  _1 = x & 15;
  c = __builtin_popcount (_1);
  if (c > 4) goto <D.4523>; else goto <D.4524>;
  <D.4523>:
  D.4525 = 7;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4526>;
  <D.4524>:
  D.4525 = c;
  goto <D.4526>;
  <D.4526>:
  return D.4525;
}



;; Function f15 (f15, funcdef_no=11, decl_uid=4499, cgraph_uid=12, symbol_order=11)

int f15 (short unsigned int s)
{
  int c;
  int D.4529;

  _1 = (unsigned int) s;
  c = __builtin_clz (_1);
  if (c <= 15) goto <D.4527>; else goto <D.4528>;
  <D.4527>:
  D.4529 = 9;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4530>;
  <D.4528>:
  D.4529 = c;
  goto <D.4530>;
  <D.4530>:
  return D.4529;
}


