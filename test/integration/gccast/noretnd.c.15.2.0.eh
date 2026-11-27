
;; Function setup (setup, funcdef_no=0, decl_uid=4469, cgraph_uid=1, symbol_order=0)

int setup (int n)
{
  int r;
  int D.4482;

  r = step (n);
  if (r < 0) goto <D.4480>; else goto <D.4481>;
  <D.4480>:
  report ("first", r);
  D.4482 = r;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4489>;
  <D.4481>:
  _1 = r + n;
  r = step (_1);
  if (r < 0) goto <D.4483>; else goto <D.4484>;
  <D.4483>:
  report ("second", r);
  D.4482 = r;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4489>;
  <D.4484>:
  _2 = r * 3;
  r = step (_2);
  if (r < 0) goto <D.4485>; else goto <D.4486>;
  <D.4485>:
  report ("third", r);
  D.4482 = r;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4489>;
  <D.4486>:
  _3 = r - n;
  r = step (_3);
  if (r < 0) goto <D.4487>; else goto <D.4488>;
  <D.4487>:
  report ("fourth", r);
  D.4482 = r;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4489>;
  <D.4488>:
  D.4482 = r;
  goto <D.4489>;
  <D.4489>:
  return D.4482;
}



;; Function run (run, funcdef_no=1, decl_uid=4473, cgraph_uid=2, symbol_order=1)

int run (int n)
{
  int r;

  r = setup (n);
  if (r < 0) goto <D.4490>; else goto <D.4491>;
  <D.4490>:
  exit (1);
  <D.4491>:
  goto <D.4477>;
  <D.4478>:
  _1 = r + -1;
  r = step (_1);
  <D.4477>:
  if (r > 0) goto <D.4478>; else goto <D.4476>;
  <D.4476>:
  _2 = r != 0;
  _3 = (int) _2;
  exit (_3);
}


