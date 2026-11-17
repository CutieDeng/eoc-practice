
;; Function g1 (g1, funcdef_no=0, decl_uid=4466, cgraph_uid=1, symbol_order=0)

int g1 (int x)
{
  int D.4479;

  if (x != 0) goto <D.4477>; else goto <D.4478>;
  <D.4477>:
  putchar (x);
  <D.4478>:
  D.4479 = x;
  goto <D.4480>;
  <D.4480>:
  return D.4479;
}



;; Function g2 (g2, funcdef_no=1, decl_uid=4469, cgraph_uid=2, symbol_order=1)

int g2 (int x)
{
  int r;
  int D.4483;

  r = 0;
  if (x > 3) goto <D.4481>; else goto <D.4482>;
  <D.4481>:
  r = ext (x);
  <D.4482>:
  D.4483 = r;
  goto <D.4484>;
  <D.4484>:
  return D.4483;
}



;; Function g3 (g3, funcdef_no=2, decl_uid=4474, cgraph_uid=3, symbol_order=2)

int g3 (int x, int y)
{
  int D.4487;

  if (x < y) goto <D.4485>; else goto <D.4486>;
  <D.4485>:
  putchar (y);
  putchar (x);
  <D.4486>:
  D.4487 = x + y;
  goto <D.4488>;
  <D.4488>:
  return D.4487;
}


