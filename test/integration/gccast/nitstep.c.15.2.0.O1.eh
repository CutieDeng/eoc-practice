
;; Function pairs (pairs, funcdef_no=0, decl_uid=4468, cgraph_uid=1, symbol_order=0)

void pairs (int argc, char * * argv)
{
  int i;

  i = 2;
  goto <D.4474>;
  <D.4473>:
  _1 = (long unsigned int) i;
  _2 = _1 * 8;
  _3 = argv + _2;
  _4 = *_3;
  _5 = (sizetype) i;
  _6 = _5 + 1;
  _7 = _6 * 8;
  _8 = argv + _7;
  _9 = *_8;
  opt2 (_4, _9);
  i = i + 2;
  <D.4474>:
  _10 = i + 1;
  if (argc > _10) goto <D.4473>; else goto <D.4471>;
  <D.4471>:
  return;
}



;; Function thirds (thirds, funcdef_no=1, decl_uid=4477, cgraph_uid=2, symbol_order=1)

void thirds (int n, int * a)
{
  int i;

  i = 0;
  goto <D.4483>;
  <D.4482>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = a + _2;
  _4 = *_3;
  use (_4);
  i = i + 3;
  <D.4483>:
  if (i < n) goto <D.4482>; else goto <D.4480>;
  <D.4480>:
  return;
}



;; Function down (down, funcdef_no=2, decl_uid=4486, cgraph_uid=3, symbol_order=2)

void down (int n, int * a)
{
  int i;

  i = n;
  goto <D.4492>;
  <D.4491>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = a + _2;
  _4 = *_3;
  use (_4);
  i = i + -2;
  <D.4492>:
  if (i > 0) goto <D.4491>; else goto <D.4489>;
  <D.4489>:
  return;
}



;; Function quarter (quarter, funcdef_no=3, decl_uid=4494, cgraph_uid=4, symbol_order=3)

unsigned int quarter (unsigned int x)
{
  unsigned int D.4497;

  D.4497 = x >> 2;
  goto <D.4498>;
  <D.4498>:
  return D.4497;
}


