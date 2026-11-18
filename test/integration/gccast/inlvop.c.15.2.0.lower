
;; Function clr (clr, funcdef_no=0, decl_uid=4463, cgraph_uid=2, symbol_order=1)

void clr (int[4] * p)
{
  int i;

  i = 0;
  goto <D.4469>;
  <D.4468>:
  (*p)[i] = 0;
  i = i + 1;
  <D.4469>:
  if (i <= 3) goto <D.4468>; else goto <D.4466>;
  <D.4466>:
  return;
}



;; Function sum (sum, funcdef_no=1, decl_uid=4471, cgraph_uid=3, symbol_order=2)

int sum (int[4] * p)
{
  int i;
  int s;
  int D.4486;

  s = 0;
  i = 0;
  goto <D.4478>;
  <D.4477>:
  _1 = (*p)[i];
  s = s + _1;
  i = i + 1;
  <D.4478>:
  if (i <= 3) goto <D.4477>; else goto <D.4475>;
  <D.4475>:
  D.4486 = s;
  goto <D.4487>;
  <D.4487>:
  return D.4486;
}



;; Function use (use, funcdef_no=2, decl_uid=4480, cgraph_uid=4, symbol_order=3)

void use ()
{
  clr (&g);
  return;
}



;; Function use2 (use2, funcdef_no=3, decl_uid=4483, cgraph_uid=5, symbol_order=4)

int use2 ()
{
  int D.4488;

  D.4488 = sum (&g);
  goto <D.4489>;
  <D.4489>:
  return D.4488;
}


