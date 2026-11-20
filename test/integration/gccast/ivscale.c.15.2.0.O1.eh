
;; Function f_outer (f_outer, funcdef_no=0, decl_uid=4467, cgraph_uid=1, symbol_order=0)

void f_outer (int n, unsigned int h, int w)
{
  int x;
  unsigned int y;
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
  i.0_1 = (unsigned int) i;
  _2 = y + i.0_1;
  _3 = (int) _2;
  work (x, _3);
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



;; Function f_two (f_two, funcdef_no=1, decl_uid=4487, cgraph_uid=2, symbol_order=1)

void f_two (int n, unsigned int h, unsigned int w)
{
  unsigned int x;
  unsigned int y;
  int i;

  i = 0;
  goto <D.4503>;
  <D.4502>:
  y = 0;
  goto <D.4501>;
  <D.4500>:
  x = 0;
  goto <D.4499>;
  <D.4498>:
  i.1_1 = (unsigned int) i;
  _2 = x + i.1_1;
  _3 = (int) _2;
  i.2_4 = (unsigned int) i;
  _5 = y + i.2_4;
  _6 = (int) _5;
  work (_3, _6);
  x = x + 1;
  <D.4499>:
  if (x < w) goto <D.4498>; else goto <D.4496>;
  <D.4496>:
  y = y + 1;
  <D.4501>:
  if (y < h) goto <D.4500>; else goto <D.4494>;
  <D.4494>:
  i = i + 1;
  <D.4503>:
  if (i < n) goto <D.4502>; else goto <D.4492>;
  <D.4492>:
  return;
}


