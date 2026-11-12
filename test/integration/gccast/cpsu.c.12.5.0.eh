
;; Function w1 (w1, funcdef_no=0, decl_uid=3609, cgraph_uid=1, symbol_order=0)

unsigned int w1 (unsigned int a, int f, unsigned int b)
{
  unsigned int w;
  unsigned int t;
  unsigned int x;
  unsigned int D.3630;

  t = -a;
  if (f > 0) goto <D.3623>; else goto <D.3624>;
  <D.3623>:
  x = 5;
  goto <D.3625>;
  <D.3624>:
  x = h (b);
  <D.3625>:
  w = t * x;
  if (b > 10) goto <D.3626>; else goto <D.3627>;
  <D.3626>:
  if (x == 5) goto <D.3628>; else goto <D.3629>;
  <D.3628>:
  D.3630 = h (w);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3631>;
  <D.3629>:
  D.3630 = w + 3;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3631>;
  <D.3627>:
  D.3630 = w;
  goto <D.3631>;
  <D.3631>:
  return D.3630;
}



;; Function w2 (w2, funcdef_no=1, decl_uid=3617, cgraph_uid=2, symbol_order=1)

unsigned int w2 (unsigned int a, int f, unsigned int b)
{
  unsigned int w;
  unsigned int t;
  unsigned int x;
  unsigned int D.3639;

  if (f > 0) goto <D.3632>; else goto <D.3633>;
  <D.3632>:
  x = 5;
  goto <D.3634>;
  <D.3633>:
  x = h (b);
  <D.3634>:
  t = -a;
  w = t * x;
  if (b > 10) goto <D.3635>; else goto <D.3636>;
  <D.3635>:
  if (x == 5) goto <D.3637>; else goto <D.3638>;
  <D.3637>:
  D.3639 = h (w);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3640>;
  <D.3638>:
  D.3639 = w + 3;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3640>;
  <D.3636>:
  D.3639 = w;
  goto <D.3640>;
  <D.3640>:
  return D.3639;
}


