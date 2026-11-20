
;; Function inner (inner, funcdef_no=0, decl_uid=4469, cgraph_uid=1, symbol_order=0)

int inner (void * p, int m)
{
  int j;
  int i;
  int s;
  int D.4504;
  int D.4503;

  s = 0;
  i = 0;
  goto <D.4481>;
  <D.4480>:
  init (p);
  j = 0;
  goto <D.4479>;
  <D.4478>:
  D.4503 = get (j);
  s = D.4503 + s;
  j = j + 1;
  <D.4479>:
  if (j <= 7) goto <D.4478>; else goto <D.4476>;
  <D.4476>:
  put (s);
  i = i + 1;
  <D.4481>:
  if (i < m) goto <D.4480>; else goto <D.4474>;
  <D.4474>:
  D.4504 = 0;
  goto <D.4505>;
  <D.4505>:
  return D.4504;
}



;; Function outer (outer, funcdef_no=1, decl_uid=4485, cgraph_uid=2, symbol_order=1)

int outer (void * p, int m, int n)
{
  int k;
  int r;
  int D.4508;

  r = 0;
  k = 0;
  goto <D.4492>;
  <D.4491>:
  r = inner (p, m);
  if (r < 0) goto <D.4506>; else goto <D.4507>;
  <D.4506>:
  goto <D.4489>;
  <D.4507>:
  k = k + 1;
  <D.4492>:
  if (k < n) goto <D.4491>; else goto <D.4489>;
  <D.4489>:
  D.4508 = r;
  goto <D.4509>;
  <D.4509>:
  return D.4508;
}



;; Function flat (flat, funcdef_no=2, decl_uid=4494, cgraph_uid=3, symbol_order=2)

int flat (int n)
{
  int i;
  int s;
  int D.4511;
  int D.4510;

  s = 0;
  i = 0;
  goto <D.4501>;
  <D.4500>:
  D.4510 = get (i);
  s = D.4510 + s;
  i = i + 1;
  <D.4501>:
  if (i < n) goto <D.4500>; else goto <D.4498>;
  <D.4498>:
  D.4511 = s;
  goto <D.4512>;
  <D.4512>:
  return D.4511;
}


