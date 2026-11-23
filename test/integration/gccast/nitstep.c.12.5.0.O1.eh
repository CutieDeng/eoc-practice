
;; Function pairs (pairs, funcdef_no=0, decl_uid=3611, cgraph_uid=1, symbol_order=0)

void pairs (int argc, char * * argv)
{
  int i;

  i = 2;
  goto <D.3617>;
  <D.3616>:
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
  <D.3617>:
  _10 = i + 1;
  if (argc > _10) goto <D.3616>; else goto <D.3614>;
  <D.3614>:
  return;
}



;; Function thirds (thirds, funcdef_no=1, decl_uid=3620, cgraph_uid=2, symbol_order=1)

void thirds (int n, int * a)
{
  int i;

  i = 0;
  goto <D.3626>;
  <D.3625>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = a + _2;
  _4 = *_3;
  use (_4);
  i = i + 3;
  <D.3626>:
  if (i < n) goto <D.3625>; else goto <D.3623>;
  <D.3623>:
  return;
}



;; Function down (down, funcdef_no=2, decl_uid=3629, cgraph_uid=3, symbol_order=2)

void down (int n, int * a)
{
  int i;

  i = n;
  goto <D.3635>;
  <D.3634>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = a + _2;
  _4 = *_3;
  use (_4);
  i = i + -2;
  <D.3635>:
  if (i > 0) goto <D.3634>; else goto <D.3632>;
  <D.3632>:
  return;
}



;; Function quarter (quarter, funcdef_no=3, decl_uid=3637, cgraph_uid=4, symbol_order=3)

unsigned int quarter (unsigned int x)
{
  unsigned int D.3640;

  D.3640 = x / 4;
  goto <D.3641>;
  <D.3641>:
  return D.3640;
}


