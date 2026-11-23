
;; Function cold_branch (cold_branch, funcdef_no=3, decl_uid=4626, cgraph_uid=4, symbol_order=3)

int cold_branch (int x)
{
  int D.4685;

  if (x > 10) goto <D.4683>; else goto <D.4684>;
  <D.4683>:
  report (x);
  <D.4684>:
  D.4685 = x + 1;
  goto <D.4686>;
  <D.4686>:
  return D.4685;
}



;; Function abort_branch (abort_branch, funcdef_no=4, decl_uid=4629, cgraph_uid=5, symbol_order=4)

int abort_branch (int x)
{
  int D.4689;

  if (x < 0) goto <D.4687>; else goto <D.4688>;
  <D.4687>:
  put (x);
  abort ();
  <D.4688>:
  D.4689 = x * 2;
  goto <D.4690>;
  <D.4690>:
  return D.4689;
}



;; Function nested_always (nested_always, funcdef_no=5, decl_uid=4633, cgraph_uid=6, symbol_order=5)

int nested_always (int n, int m)
{
  int j;
  int i;
  int s;
  int D.4692;
  int D.4691;

  s = 0;
  i = 0;
  goto <D.4645>;
  <D.4644>:
  j = 0;
  goto <D.4643>;
  <D.4642>:
  _1 = i + j;
  D.4691 = get (_1);
  s = D.4691 + s;
  j = j + 1;
  <D.4643>:
  if (j < m) goto <D.4642>; else goto <D.4640>;
  <D.4640>:
  i = i + 1;
  <D.4645>:
  if (i < n) goto <D.4644>; else goto <D.4638>;
  <D.4638>:
  D.4692 = s;
  goto <D.4693>;
  <D.4693>:
  return D.4692;
}



;; Function nested_guarded (nested_guarded, funcdef_no=6, decl_uid=4648, cgraph_uid=7, symbol_order=6)

int nested_guarded (int n, int m)
{
  int j;
  int i;
  int s;
  int D.4697;
  int D.4696;

  s = 0;
  i = 0;
  goto <D.4660>;
  <D.4659>:
  _1 = get (i);
  if (_1 != 0) goto <D.4694>; else goto <D.4695>;
  <D.4694>:
  j = 0;
  goto <D.4658>;
  <D.4657>:
  D.4696 = get (j);
  s = D.4696 + s;
  j = j + 1;
  <D.4658>:
  if (j < m) goto <D.4657>; else goto <D.4655>;
  <D.4655>:
  <D.4695>:
  put (i);
  i = i + 1;
  <D.4660>:
  if (i < n) goto <D.4659>; else goto <D.4653>;
  <D.4653>:
  D.4697 = s;
  goto <D.4698>;
  <D.4698>:
  return D.4697;
}



;; Function two_inner (two_inner, funcdef_no=7, decl_uid=4663, cgraph_uid=8, symbol_order=7)

int two_inner (int n, int m)
{
  int k;
  int r;
  int j;
  int i;
  int s;
  int D.4704;
  int D.4701;

  s = 0;
  i = 0;
  goto <D.4681>;
  <D.4680>:
  j = 0;
  goto <D.4675>;
  <D.4674>:
  r = get (j);
  if (r < 0) goto <D.4699>; else goto <D.4700>;
  <D.4699>:
  D.4701 = -1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4705>;
  <D.4700>:
  if (r != 0) goto <D.4702>; else goto <D.4703>;
  <D.4702>:
  goto <D.4672>;
  <D.4703>:
  j = j + 1;
  <D.4675>:
  if (j < m) goto <D.4674>; else goto <D.4672>;
  <D.4672>:
  k = 0;
  goto <D.4679>;
  <D.4678>:
  D.4704 = get (k);
  s = D.4704 + s;
  k = k + 1;
  <D.4679>:
  if (k < m) goto <D.4678>; else goto <D.4676>;
  <D.4676>:
  i = i + 1;
  <D.4681>:
  if (i < n) goto <D.4680>; else goto <D.4670>;
  <D.4670>:
  D.4701 = s;
  goto <D.4705>;
  <D.4705>:
  return D.4701;
}


