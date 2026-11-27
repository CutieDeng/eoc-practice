
;; Function scan (scan, funcdef_no=0, decl_uid=3610, cgraph_uid=1, symbol_order=0)

int scan (int argc, char * * argv)
{
  int v;
  int D.3620;

  v = 0;
  argc = argc + -1;
  argv = argv + 8;
  goto <D.3614>;
  <D.3615>:
  _1 = *argv;
  _2 = match (_1);
  if (_2 != 0) goto <D.3617>; else goto <D.3618>;
  <D.3617>:
  v = v + 1;
  argc = argc + -1;
  argv = argv + 8;
  goto <D.3619>;
  <D.3618>:
  D.3620 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3621>;
  <D.3619>:
  <D.3614>:
  if (argc != 0) goto <D.3615>; else goto <D.3613>;
  <D.3613>:
  use (v);
  D.3620 = 0;
  goto <D.3621>;
  <D.3621>:
  return D.3620;
}


