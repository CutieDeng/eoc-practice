
;; Function scan (scan, funcdef_no=0, decl_uid=4466, cgraph_uid=1, symbol_order=0)

int scan (int argc)
{
  int v;
  int D.4476;

  v = 0;
  argc = argc + -1;
  goto <D.4470>;
  <D.4471>:
  _1 = match (argc);
  if (_1 != 0) goto <D.4473>; else goto <D.4474>;
  <D.4473>:
  v = v + 3;
  argc = argc + -1;
  goto <D.4475>;
  <D.4474>:
  D.4476 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4477>;
  <D.4475>:
  <D.4470>:
  if (argc != 0) goto <D.4471>; else goto <D.4469>;
  <D.4469>:
  use (v);
  D.4476 = 0;
  goto <D.4477>;
  <D.4477>:
  return D.4476;
}


