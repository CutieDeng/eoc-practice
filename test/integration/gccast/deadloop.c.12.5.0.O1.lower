
;; Function dead_loop (dead_loop, funcdef_no=0, decl_uid=3607, cgraph_uid=1, symbol_order=0)

int dead_loop (int k)
{
  int i;
  int n;
  int s;
  int D.3621;
  int D.3620;

  s = 0;
  n = 0;
  i = 0;
  goto <D.3615>;
  <D.3614>:
  D.3620 = g (i);
  s = D.3620 + s;
  i = i + 1;
  <D.3615>:
  if (i < n) goto <D.3614>; else goto <D.3612>;
  <D.3612>:
  D.3621 = s + k;
  goto <D.3622>;
  <D.3622>:
  return D.3621;
}



;; Function no_loop (no_loop, funcdef_no=1, decl_uid=3617, cgraph_uid=2, symbol_order=1)

int no_loop (int k)
{
  int D.3623;

  _1 = g (k);
  D.3623 = _1 + 1;
  goto <D.3624>;
  <D.3624>:
  return D.3623;
}


