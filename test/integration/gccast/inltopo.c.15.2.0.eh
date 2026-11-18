
;; Function use (use, funcdef_no=0, decl_uid=4467, cgraph_uid=2, symbol_order=1)

void use ()
{
  clr (&g);
  return;
}



;; Function use2 (use2, funcdef_no=1, decl_uid=4470, cgraph_uid=3, symbol_order=2)

int use2 ()
{
  int D.4490;

  D.4490 = sum (&g);
  goto <D.4491>;
  <D.4491>:
  return D.4490;
}



;; Function clr (clr, funcdef_no=2, decl_uid=4463, cgraph_uid=4, symbol_order=3)

void clr (int[4] * p)
{
  int i;

  i = 0;
  goto <D.4479>;
  <D.4478>:
  (*p)[i] = 0;
  i = i + 1;
  <D.4479>:
  if (i <= 3) goto <D.4478>; else goto <D.4476>;
  <D.4476>:
  return;
}



;; Function sum (sum, funcdef_no=3, decl_uid=4465, cgraph_uid=5, symbol_order=4)

int sum (int[4] * p)
{
  int i;
  int s;
  int D.4492;

  s = 0;
  i = 0;
  goto <D.4488>;
  <D.4487>:
  _1 = (*p)[i];
  s = s + _1;
  i = i + 1;
  <D.4488>:
  if (i <= 3) goto <D.4487>; else goto <D.4485>;
  <D.4485>:
  D.4492 = s;
  goto <D.4493>;
  <D.4493>:
  return D.4492;
}


