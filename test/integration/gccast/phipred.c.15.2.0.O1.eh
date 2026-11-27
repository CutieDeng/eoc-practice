
;; Function lo (lo, funcdef_no=0, decl_uid=4466, cgraph_uid=1, symbol_order=0)

int lo (int x)
{
  int r;
  int D.4480;

  r = step (x);
  if (r < 0) goto <D.4478>; else goto <D.4479>;
  <D.4478>:
  D.4480 = r;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4481>;
  <D.4479>:
  D.4480 = 0;
  goto <D.4481>;
  <D.4481>:
  return D.4480;
}



;; Function hi (hi, funcdef_no=1, decl_uid=4470, cgraph_uid=2, symbol_order=1)

int hi (int x)
{
  int r;
  int D.4484;

  r = step (x);
  if (r > 9) goto <D.4482>; else goto <D.4483>;
  <D.4482>:
  D.4484 = r;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4485>;
  <D.4483>:
  D.4484 = 9;
  goto <D.4485>;
  <D.4485>:
  return D.4484;
}



;; Function sel (sel, funcdef_no=2, decl_uid=4474, cgraph_uid=3, symbol_order=2)

int sel (int x)
{
  int r;
  int D.4488;

  r = step (x);
  if (r < 0) goto <D.4486>; else goto <D.4487>;
  <D.4486>:
  D.4488 = other ();
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4489>;
  <D.4487>:
  D.4488 = 0;
  goto <D.4489>;
  <D.4489>:
  return D.4488;
}


