
;; Function die (die, funcdef_no=0, decl_uid=4465, cgraph_uid=2, symbol_order=1)

void die (int c)
{
  gv = c;
  stop (c);
}



;; Function level (level, funcdef_no=1, decl_uid=4468, cgraph_uid=3, symbol_order=2)

int level ()
{
  int D.4478;

  D.4478 = gv;
  goto <D.4479>;
  <D.4479>:
  return D.4478;
}



;; Function check (check, funcdef_no=2, decl_uid=4471, cgraph_uid=4, symbol_order=3)

int check (int n)
{
  int D.4482;

  if (n < 0) goto <D.4480>; else goto <D.4481>;
  <D.4480>:
  die (n);
  <D.4481>:
  D.4482 = n * 2;
  goto <D.4483>;
  <D.4483>:
  return D.4482;
}



;; Function use (use, funcdef_no=3, decl_uid=4475, cgraph_uid=5, symbol_order=4)

int use (int n, int m)
{
  int D.4484;

  _1 = check (n);
  _2 = check (m);
  D.4484 = _1 + _2;
  goto <D.4485>;
  <D.4485>:
  return D.4484;
}


