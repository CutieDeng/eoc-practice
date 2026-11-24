
;; Function serve (serve, funcdef_no=0, decl_uid=3611, cgraph_uid=1, symbol_order=0)

void serve ()
{
  int c;

  <D.3616>:
  c = get ();
  if (c < 0) goto <D.3621>; else goto <D.3622>;
  <D.3621>:
  stop (1);
  <D.3622>:
  put (c);
  goto <D.3616>;
}



;; Function once (once, funcdef_no=1, decl_uid=3618, cgraph_uid=2, symbol_order=1)

int once (int n)
{
  int D.3625;

  if (n > 0) goto <D.3623>; else goto <D.3624>;
  <D.3623>:
  put (n);
  <D.3624>:
  D.3625 = get ();
  goto <D.3626>;
  <D.3626>:
  return D.3625;
}


