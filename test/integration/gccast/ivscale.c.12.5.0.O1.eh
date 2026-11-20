
;; Function f_outer (f_outer, funcdef_no=0, decl_uid=3610, cgraph_uid=1, symbol_order=0)

void f_outer (int n, unsigned int h, int w)
{
  int x;
  unsigned int y;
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
  i.0_1 = (unsigned int) i;
  _2 = y + i.0_1;
  _3 = (int) _2;
  work (x, _3);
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



;; Function f_two (f_two, funcdef_no=1, decl_uid=3630, cgraph_uid=2, symbol_order=1)

void f_two (int n, unsigned int h, unsigned int w)
{
  unsigned int x;
  unsigned int y;
  int i;

  i = 0;
  goto <D.3646>;
  <D.3645>:
  y = 0;
  goto <D.3644>;
  <D.3643>:
  x = 0;
  goto <D.3642>;
  <D.3641>:
  i.1_1 = (unsigned int) i;
  _2 = x + i.1_1;
  _3 = (int) _2;
  i.2_4 = (unsigned int) i;
  _5 = y + i.2_4;
  _6 = (int) _5;
  work (_3, _6);
  x = x + 1;
  <D.3642>:
  if (x < w) goto <D.3641>; else goto <D.3639>;
  <D.3639>:
  y = y + 1;
  <D.3644>:
  if (y < h) goto <D.3643>; else goto <D.3637>;
  <D.3637>:
  i = i + 1;
  <D.3646>:
  if (i < n) goto <D.3645>; else goto <D.3635>;
  <D.3635>:
  return;
}


