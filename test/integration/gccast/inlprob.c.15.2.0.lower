
;; Function caller (caller, funcdef_no=1, decl_uid=4471, cgraph_uid=2, symbol_order=1)

int caller (int fd)
{
  int r;
  int D.4477;

  r = 0;
  note (fd);
  _1 = isset (fd);
  if (_1 != 0) goto <D.4475>; else goto <D.4476>;
  <D.4475>:
  r = 1;
  <D.4476>:
  note (r);
  D.4477 = r;
  goto <D.4478>;
  <D.4478>:
  return D.4477;
}



;; Function isset (isset, funcdef_no=0, decl_uid=4468, cgraph_uid=1, symbol_order=0)

__attribute__((always_inline))
int isset (int fd)
{
  int D.4481;

  _1 = probe (fd);
  if (_1 != 0) goto <D.4479>; else goto <D.4480>;
  <D.4479>:
  D.4481 = act (fd);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4482>;
  <D.4480>:
  D.4481 = 0;
  goto <D.4482>;
  <D.4482>:
  return D.4481;
}


