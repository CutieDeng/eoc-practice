
;; Function r1 (r1, funcdef_no=0, decl_uid=3606, cgraph_uid=1, symbol_order=0)

long unsigned int r1 (int * p, int n)
{
  int i;
  int x;
  long unsigned int t;
  long unsigned int D.3638;

  t = 0;
  x = *p;
  i = 0;
  goto <D.3614>;
  <D.3613>:
  _1 = (long unsigned int) i;
  p.0_2 = (long unsigned int) p;
  _3 = _1 + p.0_2;
  t = t + _3;
  i = i + 1;
  <D.3614>:
  if (i < n) goto <D.3613>; else goto <D.3611>;
  <D.3611>:
  _4 = (long unsigned int) x;
  D.3638 = t + _4;
  goto <D.3639>;
  <D.3639>:
  return D.3638;
}



;; Function r2 (r2, funcdef_no=1, decl_uid=3618, cgraph_uid=2, symbol_order=1)

unsigned int r2 (unsigned int * a, unsigned int k, int n)
{
  int i;
  unsigned int t;
  unsigned int D.3640;

  t = 0;
  i = 0;
  goto <D.3625>;
  <D.3624>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = a + _2;
  _4 = *_3;
  _5 = k + _4;
  t = t + _5;
  i = i + 1;
  <D.3625>:
  if (i < n) goto <D.3624>; else goto <D.3622>;
  <D.3622>:
  D.3640 = t;
  goto <D.3641>;
  <D.3641>:
  return D.3640;
}



;; Function r3 (r3, funcdef_no=2, decl_uid=3629, cgraph_uid=3, symbol_order=2)

unsigned int r3 (unsigned int * a, unsigned int * b, int n)
{
  int i;
  unsigned int t;
  unsigned int D.3642;

  t = 1;
  i = 0;
  goto <D.3636>;
  <D.3635>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = a + _2;
  _4 = *_3;
  _5 = t + _4;
  _6 = (long unsigned int) i;
  _7 = _6 * 4;
  _8 = b + _7;
  _9 = *_8;
  t = _5 + _9;
  i = i + 1;
  <D.3636>:
  if (i < n) goto <D.3635>; else goto <D.3633>;
  <D.3633>:
  D.3642 = t;
  goto <D.3643>;
  <D.3643>:
  return D.3642;
}


