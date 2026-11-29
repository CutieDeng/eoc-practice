
;; Function f1 (f1, funcdef_no=0, decl_uid=4462, cgraph_uid=1, symbol_order=0)

int f1 (unsigned int x)
{
  int D.4510;

  D.4510 = __builtin_parity (x);
  goto <D.4511>;
  <D.4511>:
  return D.4510;
}



;; Function f3 (f3, funcdef_no=1, decl_uid=4465, cgraph_uid=2, symbol_order=1)

int f3 (unsigned int x)
{
  int D.4512;

  _1 = x == 0;
  D.4512 = (int) _1;
  goto <D.4513>;
  <D.4513>:
  return D.4512;
}



;; Function f4 (f4, funcdef_no=2, decl_uid=4468, cgraph_uid=3, symbol_order=2)

int f4 (unsigned int x)
{
  int D.4514;

  _1 = x | 1;
  D.4514 = __builtin_ctz (_1);
  goto <D.4515>;
  <D.4515>:
  return D.4514;
}



;; Function f5 (f5, funcdef_no=3, decl_uid=4471, cgraph_uid=4, symbol_order=3)

unsigned int f5 (unsigned int x)
{
  unsigned int D.4516;

  _1 = __builtin_bswap32 (x);
  D.4516 = __builtin_bswap32 (_1);
  goto <D.4517>;
  <D.4517>:
  return D.4516;
}



;; Function f6 (f6, funcdef_no=4, decl_uid=4474, cgraph_uid=5, symbol_order=4)

int f6 (unsigned int x)
{
  int D.4518;

  _1 = ~x;
  D.4518 = __builtin_parity (_1);
  goto <D.4519>;
  <D.4519>:
  return D.4518;
}



;; Function f7 (f7, funcdef_no=5, decl_uid=4477, cgraph_uid=6, symbol_order=5)

int f7 (short unsigned int s)
{
  int D.4520;

  _1 = (unsigned int) s;
  D.4520 = __builtin_clz (_1);
  goto <D.4521>;
  <D.4521>:
  return D.4520;
}



;; Function f8 (f8, funcdef_no=6, decl_uid=4480, cgraph_uid=7, symbol_order=6)

int f8 (int x)
{
  int D.4522;

  _1 = x == 0;
  D.4522 = (int) _1;
  goto <D.4523>;
  <D.4523>:
  return D.4522;
}



;; Function f9 (f9, funcdef_no=7, decl_uid=4483, cgraph_uid=8, symbol_order=7)

int f9 (long unsigned int x)
{
  int D.4524;

  _1 = x & 255;
  D.4524 = __builtin_popcountl (_1);
  goto <D.4525>;
  <D.4525>:
  return D.4524;
}



;; Function f12 (f12, funcdef_no=8, decl_uid=4486, cgraph_uid=9, symbol_order=8)

int f12 (unsigned int x)
{
  int t;
  int D.4526;

  t = __builtin_popcount (x);
  D.4526 = t & 1;
  goto <D.4527>;
  <D.4527>:
  return D.4526;
}



;; Function f13 (f13, funcdef_no=9, decl_uid=4490, cgraph_uid=10, symbol_order=9)

int f13 (unsigned int x)
{
  unsigned int y;
  int t;
  int D.4528;

  t = __builtin_parity (x);
  y = ~x;
  _1 = __builtin_parity (y);
  D.4528 = t + _1;
  goto <D.4529>;
  <D.4529>:
  return D.4528;
}



;; Function f14 (f14, funcdef_no=10, decl_uid=4495, cgraph_uid=11, symbol_order=10)

int f14 (unsigned int x)
{
  int c;
  int D.4532;

  _1 = x & 15;
  c = __builtin_popcount (_1);
  if (c > 4) goto <D.4530>; else goto <D.4531>;
  <D.4530>:
  D.4532 = 7;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4533>;
  <D.4531>:
  D.4532 = c;
  goto <D.4533>;
  <D.4533>:
  return D.4532;
}



;; Function f15 (f15, funcdef_no=11, decl_uid=4499, cgraph_uid=12, symbol_order=11)

int f15 (short unsigned int s)
{
  int c;
  int D.4536;

  _1 = (unsigned int) s;
  c = __builtin_clz (_1);
  if (c <= 15) goto <D.4534>; else goto <D.4535>;
  <D.4534>:
  D.4536 = 9;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4537>;
  <D.4535>:
  D.4536 = c;
  goto <D.4537>;
  <D.4537>:
  return D.4536;
}



;; Function f2 (f2, funcdef_no=12, decl_uid=4503, cgraph_uid=13, symbol_order=12)

int f2 (unsigned char c)
{
  int D.4538;

  _1 = (unsigned int) c;
  D.4538 = __builtin_popcount (_1);
  goto <D.4539>;
  <D.4539>:
  return D.4538;
}



;; Function f16 (f16, funcdef_no=13, decl_uid=4506, cgraph_uid=14, symbol_order=13)

int f16 (unsigned int x)
{
  int c;
  int D.4542;

  _1 = x | 1;
  _2 = (int) _1;
  c = __builtin_ffs (_2);
  if (c == 0) goto <D.4540>; else goto <D.4541>;
  <D.4540>:
  D.4542 = 5;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4543>;
  <D.4541>:
  D.4542 = c;
  goto <D.4543>;
  <D.4543>:
  return D.4542;
}


