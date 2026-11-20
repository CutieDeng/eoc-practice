
;; Function outer (outer, funcdef_no=1, decl_uid=3628, cgraph_uid=2, symbol_order=1)

int outer (void * p, int m, int n)
{
  int k;
  int r;
  int D.3647;

  r = 0;
  k = 0;
  goto <D.3635>;
  <D.3634>:
  r = inner (p, m);
  if (r < 0) goto <D.3632>; else goto <D.3646>;
  <D.3646>:
  k = k + 1;
  <D.3635>:
  if (k < n) goto <D.3634>; else goto <D.3632>;
  <D.3632>:
  D.3647 = r;
  goto <D.3648>;
  <D.3648>:
  return D.3647;
}



;; Function inner (inner, funcdef_no=0, decl_uid=3612, cgraph_uid=1, symbol_order=0)

int inner (void * p, int m)
{
  int j;
  int i;
  int s;
  int D.3650;
  int D.3649;

  s = 0;
  i = 0;
  goto <D.3624>;
  <D.3623>:
  init (p);
  j = 0;
  goto <D.3622>;
  <D.3621>:
  D.3649 = get (j);
  s = D.3649 + s;
  j = j + 1;
  <D.3622>:
  if (j <= 7) goto <D.3621>; else goto <D.3619>;
  <D.3619>:
  put (s);
  i = i + 1;
  <D.3624>:
  if (i < m) goto <D.3623>; else goto <D.3617>;
  <D.3617>:
  D.3650 = 0;
  goto <D.3651>;
  <D.3651>:
  return D.3650;
}



;; Function flat (flat, funcdef_no=2, decl_uid=3637, cgraph_uid=3, symbol_order=2)

int flat (int n)
{
  int i;
  int s;
  int D.3653;
  int D.3652;

  s = 0;
  i = 0;
  goto <D.3644>;
  <D.3643>:
  D.3652 = get (i);
  s = D.3652 + s;
  i = i + 1;
  <D.3644>:
  if (i < n) goto <D.3643>; else goto <D.3641>;
  <D.3641>:
  D.3653 = s;
  goto <D.3654>;
  <D.3654>:
  return D.3653;
}


