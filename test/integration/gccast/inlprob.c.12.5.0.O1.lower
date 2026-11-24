
;; Function caller (caller, funcdef_no=1, decl_uid=3614, cgraph_uid=2, symbol_order=1)

int caller (int fd)
{
  int r;
  int D.3620;

  r = 0;
  note (fd);
  _1 = isset (fd);
  if (_1 != 0) goto <D.3618>; else goto <D.3619>;
  <D.3618>:
  r = 1;
  <D.3619>:
  note (r);
  D.3620 = r;
  goto <D.3621>;
  <D.3621>:
  return D.3620;
}



;; Function isset (isset, funcdef_no=0, decl_uid=3611, cgraph_uid=1, symbol_order=0)

__attribute__((always_inline))
int isset (int fd)
{
  int D.3624;

  _1 = probe (fd);
  if (_1 != 0) goto <D.3622>; else goto <D.3623>;
  <D.3622>:
  D.3624 = act (fd);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3625>;
  <D.3623>:
  D.3624 = 0;
  goto <D.3625>;
  <D.3625>:
  return D.3624;
}


