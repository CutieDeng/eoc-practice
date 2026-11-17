
;; Function g1 (g1, funcdef_no=0, decl_uid=3609, cgraph_uid=1, symbol_order=0)

int g1 (int x)
{
  int D.3622;

  if (x != 0) goto <D.3620>; else goto <D.3621>;
  <D.3620>:
  putchar (x);
  <D.3621>:
  D.3622 = x;
  goto <D.3623>;
  <D.3623>:
  return D.3622;
}



;; Function g2 (g2, funcdef_no=1, decl_uid=3612, cgraph_uid=2, symbol_order=1)

int g2 (int x)
{
  int r;
  int D.3626;

  r = 0;
  if (x > 3) goto <D.3624>; else goto <D.3625>;
  <D.3624>:
  r = ext (x);
  <D.3625>:
  D.3626 = r;
  goto <D.3627>;
  <D.3627>:
  return D.3626;
}



;; Function g3 (g3, funcdef_no=2, decl_uid=3617, cgraph_uid=3, symbol_order=2)

int g3 (int x, int y)
{
  int D.3630;

  if (x < y) goto <D.3628>; else goto <D.3629>;
  <D.3628>:
  putchar (y);
  putchar (x);
  <D.3629>:
  D.3630 = x + y;
  goto <D.3631>;
  <D.3631>:
  return D.3630;
}


