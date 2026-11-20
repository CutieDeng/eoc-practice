
;; Function f_nest (f_nest, funcdef_no=0, decl_uid=4467, cgraph_uid=1, symbol_order=0)

void f_nest (int n, int h, int w)
{
  int x;
  int y;
  int i;

  i = 0;
  goto <D.4483>;
  <D.4482>:
  y = 0;
  goto <D.4481>;
  <D.4480>:
  x = 0;
  goto <D.4479>;
  <D.4478>:
  _1 = y + i;
  work (x, _1);
  x = x + 1;
  <D.4479>:
  if (x < w) goto <D.4478>; else goto <D.4476>;
  <D.4476>:
  y = y + 1;
  <D.4481>:
  if (y < h) goto <D.4480>; else goto <D.4474>;
  <D.4474>:
  i = i + 1;
  <D.4483>:
  if (i < n) goto <D.4482>; else goto <D.4472>;
  <D.4472>:
  return;
}


