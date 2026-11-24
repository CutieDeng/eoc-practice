
;; Function serve (serve, funcdef_no=0, decl_uid=4468, cgraph_uid=1, symbol_order=0)

void serve ()
{
  int c;

  <D.4473>:
  c = get ();
  if (c < 0) goto <D.4478>; else goto <D.4479>;
  <D.4478>:
  stop (1);
  <D.4479>:
  put (c);
  goto <D.4473>;
}



;; Function once (once, funcdef_no=1, decl_uid=4475, cgraph_uid=2, symbol_order=1)

int once (int n)
{
  int D.4482;

  if (n > 0) goto <D.4480>; else goto <D.4481>;
  <D.4480>:
  put (n);
  <D.4481>:
  D.4482 = get ();
  goto <D.4483>;
  <D.4483>:
  return D.4482;
}


