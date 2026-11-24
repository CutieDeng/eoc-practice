
;; Function die (die, funcdef_no=0, decl_uid=3608, cgraph_uid=1, symbol_order=1)

void die (int c)
{
  gv = c;
  stop (c);
}



;; Function level (level, funcdef_no=1, decl_uid=3611, cgraph_uid=2, symbol_order=2)

int level ()
{
  int D.3621;

  D.3621 = gv;
  goto <D.3622>;
  <D.3622>:
  return D.3621;
}



;; Function check (check, funcdef_no=2, decl_uid=3614, cgraph_uid=3, symbol_order=3)

int check (int n)
{
  int D.3625;

  if (n < 0) goto <D.3623>; else goto <D.3624>;
  <D.3623>:
  die (n);
  <D.3624>:
  D.3625 = n * 2;
  goto <D.3626>;
  <D.3626>:
  return D.3625;
}



;; Function use (use, funcdef_no=3, decl_uid=3618, cgraph_uid=4, symbol_order=4)

int use (int n, int m)
{
  int D.3627;

  _1 = check (n);
  _2 = check (m);
  D.3627 = _1 + _2;
  goto <D.3628>;
  <D.3628>:
  return D.3627;
}


