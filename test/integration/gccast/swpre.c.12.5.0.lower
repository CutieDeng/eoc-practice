
;; Function f (f, funcdef_no=0, decl_uid=3609, cgraph_uid=1, symbol_order=0)

int f (int n)
{
  int j;
  int i;
  int s;
  int D.3628;

  s = 0;
  i = 0;
  goto <D.3626>;
  <D.3625>:
  _1 = get ();
  switch (_1) <default: <D.3617>, case 1: <D.3613>, case 2: <D.3614>, case 3: <D.3616>>
  <D.3613>:
  s = s + 1;
  goto <D.3620>;
  <D.3614>:
  j = 0;
  goto <D.3624>;
  <D.3623>:
  use (j);
  j = j + 1;
  <D.3624>:
  if (j < i) goto <D.3623>; else goto <D.3621>;
  <D.3621>:
  goto <D.3620>;
  <D.3616>:
  s = s + -2;
  goto <D.3620>;
  <D.3617>:
  // predicted unlikely by continue predictor.
  goto <D.3619>;
  <D.3620>:
  <D.3619>:
  i = i + 1;
  <D.3626>:
  if (i < n) goto <D.3625>; else goto <D.3618>;
  <D.3618>:
  D.3628 = s;
  goto <D.3629>;
  <D.3629>:
  return D.3628;
}


