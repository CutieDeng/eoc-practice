
;; Function run (run, funcdef_no=1, decl_uid=3616, cgraph_uid=2, symbol_order=1)

int run (int n)
{
  int r;

  r = setup (n);
  if (r < 0) goto <D.3623>; else goto <D.3624>;
  <D.3623>:
  exit (1);
  <D.3624>:
  goto <D.3620>;
  <D.3621>:
  _1 = r + -1;
  r = step (_1);
  <D.3620>:
  if (r > 0) goto <D.3621>; else goto <D.3619>;
  <D.3619>:
  _2 = r != 0;
  _3 = (int) _2;
  exit (_3);
}



;; Function setup (setup, funcdef_no=0, decl_uid=3612, cgraph_uid=1, symbol_order=0)

int setup (int n)
{
  int r;
  int D.3627;

  r = step (n);
  if (r < 0) goto <D.3625>; else goto <D.3626>;
  <D.3625>:
  report ("first", r);
  D.3627 = r;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3634>;
  <D.3626>:
  _1 = r + n;
  r = step (_1);
  if (r < 0) goto <D.3628>; else goto <D.3629>;
  <D.3628>:
  report ("second", r);
  D.3627 = r;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3634>;
  <D.3629>:
  _2 = r * 3;
  r = step (_2);
  if (r < 0) goto <D.3630>; else goto <D.3631>;
  <D.3630>:
  report ("third", r);
  D.3627 = r;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3634>;
  <D.3631>:
  _3 = r - n;
  r = step (_3);
  if (r < 0) goto <D.3632>; else goto <D.3633>;
  <D.3632>:
  report ("fourth", r);
  D.3627 = r;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3634>;
  <D.3633>:
  D.3627 = r;
  goto <D.3634>;
  <D.3634>:
  return D.3627;
}


