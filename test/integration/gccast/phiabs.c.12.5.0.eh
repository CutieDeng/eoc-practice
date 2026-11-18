
;; Function a1 (a1, funcdef_no=0, decl_uid=3605, cgraph_uid=1, symbol_order=0)

int a1 (int a)
{
  int r;
  int D.3615;

  r = a;
  if (a < 0) goto <D.3613>; else goto <D.3614>;
  <D.3613>:
  r = -a;
  <D.3614>:
  D.3615 = r;
  goto <D.3616>;
  <D.3616>:
  return D.3615;
}



;; Function a2 (a2, funcdef_no=1, decl_uid=3609, cgraph_uid=2, symbol_order=1)

int a2 (int a)
{
  int r;
  int D.3619;

  r = a;
  if (a > 0) goto <D.3617>; else goto <D.3618>;
  <D.3617>:
  r = -a;
  <D.3618>:
  D.3619 = r;
  goto <D.3620>;
  <D.3620>:
  return D.3619;
}


