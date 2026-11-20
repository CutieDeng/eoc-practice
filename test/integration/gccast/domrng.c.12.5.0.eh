
;; Function f_nest (f_nest, funcdef_no=0, decl_uid=3610, cgraph_uid=1, symbol_order=0)

void f_nest (int n, int h, int w)
{
  int x;
  int y;
  int i;

  i = 0;
  goto <D.3626>;
  <D.3625>:
  y = 0;
  goto <D.3624>;
  <D.3623>:
  x = 0;
  goto <D.3622>;
  <D.3621>:
  _1 = y + i;
  work (x, _1);
  x = x + 1;
  <D.3622>:
  if (x < w) goto <D.3621>; else goto <D.3619>;
  <D.3619>:
  y = y + 1;
  <D.3624>:
  if (y < h) goto <D.3623>; else goto <D.3617>;
  <D.3617>:
  i = i + 1;
  <D.3626>:
  if (i < n) goto <D.3625>; else goto <D.3615>;
  <D.3615>:
  return;
}


