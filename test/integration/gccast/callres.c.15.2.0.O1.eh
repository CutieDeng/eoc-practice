
;; Function f1 (f1, funcdef_no=0, decl_uid=4462, cgraph_uid=1, symbol_order=0)

int f1 (unsigned int x)
{
  int D.4498;

  D.4498 = __builtin_parity (x);
  goto <D.4499>;
  <D.4499>:
  return D.4498;
}



;; Function f3 (f3, funcdef_no=1, decl_uid=4465, cgraph_uid=2, symbol_order=1)

int f3 (unsigned int x)
{
  int D.4500;

  _1 = x == 0;
  D.4500 = (int) _1;
  goto <D.4501>;
  <D.4501>:
  return D.4500;
}



;; Function f4 (f4, funcdef_no=2, decl_uid=4468, cgraph_uid=3, symbol_order=2)

int f4 (unsigned int x)
{
  int D.4502;

  _1 = x | 1;
  D.4502 = __builtin_ctz (_1);
  goto <D.4503>;
  <D.4503>:
  return D.4502;
}



;; Function f5 (f5, funcdef_no=3, decl_uid=4471, cgraph_uid=4, symbol_order=3)

unsigned int f5 (unsigned int x)
{
  unsigned int D.4504;

  _1 = __builtin_bswap32 (x);
  D.4504 = __builtin_bswap32 (_1);
  goto <D.4505>;
  <D.4505>:
  return D.4504;
}



;; Function f6 (f6, funcdef_no=4, decl_uid=4474, cgraph_uid=5, symbol_order=4)

int f6 (unsigned int x)
{
  int D.4506;

  _1 = ~x;
  D.4506 = __builtin_parity (_1);
  goto <D.4507>;
  <D.4507>:
  return D.4506;
}



;; Function f7 (f7, funcdef_no=5, decl_uid=4477, cgraph_uid=6, symbol_order=5)

int f7 (short unsigned int s)
{
  int D.4508;

  _1 = (unsigned int) s;
  D.4508 = __builtin_clz (_1);
  goto <D.4509>;
  <D.4509>:
  return D.4508;
}



;; Function f8 (f8, funcdef_no=6, decl_uid=4480, cgraph_uid=7, symbol_order=6)

int f8 (int x)
{
  int D.4510;

  _1 = x == 0;
  D.4510 = (int) _1;
  goto <D.4511>;
  <D.4511>:
  return D.4510;
}



;; Function f9 (f9, funcdef_no=7, decl_uid=4483, cgraph_uid=8, symbol_order=7)

int f9 (long unsigned int x)
{
  int D.4512;

  _1 = x & 255;
  D.4512 = __builtin_popcountl (_1);
  goto <D.4513>;
  <D.4513>:
  return D.4512;
}



;; Function f10 (f10, funcdef_no=8, decl_uid=4486, cgraph_uid=9, symbol_order=8)

double f10 (double x)
{
  double D.4514;

  D.4514 = ABS_EXPR <x>;
  goto <D.4515>;
  <D.4515>:
  return D.4514;
}



;; Function f12 (f12, funcdef_no=9, decl_uid=4489, cgraph_uid=10, symbol_order=9)

int f12 (unsigned int x)
{
  int t;
  int D.4516;

  t = __builtin_popcount (x);
  D.4516 = t & 1;
  goto <D.4517>;
  <D.4517>:
  return D.4516;
}



;; Function f13 (f13, funcdef_no=10, decl_uid=4493, cgraph_uid=11, symbol_order=10)

int f13 (unsigned int x)
{
  unsigned int y;
  int t;
  int D.4518;

  t = __builtin_parity (x);
  y = ~x;
  _1 = __builtin_parity (y);
  D.4518 = t + _1;
  goto <D.4519>;
  <D.4519>:
  return D.4518;
}


