
;; Function clr (clr, funcdef_no=0, decl_uid=3606, cgraph_uid=1, symbol_order=1)

void clr (int[4] * p)
{
  int i;

  i = 0;
  goto <D.3612>;
  <D.3611>:
  (*p)[i] = 0;
  i = i + 1;
  <D.3612>:
  if (i <= 3) goto <D.3611>; else goto <D.3609>;
  <D.3609>:
  return;
}



;; Function sum (sum, funcdef_no=1, decl_uid=3614, cgraph_uid=2, symbol_order=2)

int sum (int[4] * p)
{
  int i;
  int s;
  int D.3629;

  s = 0;
  i = 0;
  goto <D.3621>;
  <D.3620>:
  _1 = (*p)[i];
  s = s + _1;
  i = i + 1;
  <D.3621>:
  if (i <= 3) goto <D.3620>; else goto <D.3618>;
  <D.3618>:
  D.3629 = s;
  goto <D.3630>;
  <D.3630>:
  return D.3629;
}



;; Function use (use, funcdef_no=2, decl_uid=3623, cgraph_uid=3, symbol_order=3)

void use ()
{
  clr (&g);
  return;
}



;; Function use2 (use2, funcdef_no=3, decl_uid=3626, cgraph_uid=4, symbol_order=4)

int use2 ()
{
  int D.3631;

  D.3631 = sum (&g);
  goto <D.3632>;
  <D.3632>:
  return D.3631;
}


