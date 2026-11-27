
;; Function scan (scan, funcdef_no=0, decl_uid=4467, cgraph_uid=1, symbol_order=0)

int scan (int argc, char * * argv)
{
  int v;
  int D.4477;

  v = 0;
  argc = argc + -1;
  argv = argv + 8;
  goto <D.4471>;
  <D.4472>:
  _1 = *argv;
  _2 = match (_1);
  if (_2 != 0) goto <D.4474>; else goto <D.4475>;
  <D.4474>:
  v = v + 1;
  argc = argc + -1;
  argv = argv + 8;
  goto <D.4476>;
  <D.4475>:
  D.4477 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4478>;
  <D.4476>:
  <D.4471>:
  if (argc != 0) goto <D.4472>; else goto <D.4470>;
  <D.4470>:
  use (v);
  D.4477 = 0;
  goto <D.4478>;
  <D.4478>:
  return D.4477;
}


