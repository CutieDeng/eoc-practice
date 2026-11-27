
;; Function f (f, funcdef_no=0, decl_uid=3613, cgraph_uid=1, symbol_order=0)

void f (int n, int m, int c)
{
  int q;
  int j;
  int i;
  int k;
  int iftmp.0;

  if (c != 0) goto <D.3633>; else goto <D.3634>;
  <D.3633>:
  iftmp.0 = 2;
  goto <D.3635>;
  <D.3634>:
  iftmp.0 = 1;
  <D.3635>:
  k = iftmp.0;
  use (k);
  if (k == 1) goto <D.3636>; else goto <D.3637>;
  <D.3636>:
  i = 0;
  goto <D.3622>;
  <D.3621>:
  use (i);
  i = i + 1;
  <D.3622>:
  if (i < n) goto <D.3621>; else goto <D.3619>;
  <D.3619>:
  goto <D.3638>;
  <D.3637>:
  j = 0;
  goto <D.3626>;
  <D.3625>:
  use2 (j);
  j = j + 1;
  <D.3626>:
  if (j < m) goto <D.3625>; else goto <D.3623>;
  <D.3623>:
  <D.3638>:
  q = get ();
  goto <D.3630>;
  <D.3629>:
  use (q);
  q = get ();
  <D.3630>:
  if (q != 0) goto <D.3629>; else goto <D.3627>;
  <D.3627>:
  return;
}


