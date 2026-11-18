
;; Function use (use, funcdef_no=0, decl_uid=3610, cgraph_uid=1, symbol_order=1)

void use ()
{
  clr (&g);
  return;
}



;; Function use2 (use2, funcdef_no=1, decl_uid=3613, cgraph_uid=2, symbol_order=2)

int use2 ()
{
  int D.3633;

  D.3633 = sum (&g);
  goto <D.3634>;
  <D.3634>:
  return D.3633;
}



;; Function clr (clr, funcdef_no=2, decl_uid=3606, cgraph_uid=3, symbol_order=3)

void clr (int[4] * p)
{
  int i;

  i = 0;
  goto <D.3622>;
  <D.3621>:
  (*p)[i] = 0;
  i = i + 1;
  <D.3622>:
  if (i <= 3) goto <D.3621>; else goto <D.3619>;
  <D.3619>:
  return;
}



;; Function sum (sum, funcdef_no=3, decl_uid=3608, cgraph_uid=4, symbol_order=4)

int sum (int[4] * p)
{
  int i;
  int s;
  int D.3635;

  s = 0;
  i = 0;
  goto <D.3631>;
  <D.3630>:
  _1 = (*p)[i];
  s = s + _1;
  i = i + 1;
  <D.3631>:
  if (i <= 3) goto <D.3630>; else goto <D.3628>;
  <D.3628>:
  D.3635 = s;
  goto <D.3636>;
  <D.3636>:
  return D.3635;
}


