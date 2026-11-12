
;; Function w1 (w1, funcdef_no=0, decl_uid=4466, cgraph_uid=1, symbol_order=0)

unsigned int w1 (unsigned int a, int f, unsigned int b)
{
  unsigned int w;
  unsigned int t;
  unsigned int x;
  unsigned int D.4487;

  t = -a;
  if (f > 0) goto <D.4480>; else goto <D.4481>;
  <D.4480>:
  x = 5;
  goto <D.4482>;
  <D.4481>:
  x = h (b);
  <D.4482>:
  w = t * x;
  if (b > 10) goto <D.4483>; else goto <D.4484>;
  <D.4483>:
  if (x == 5) goto <D.4485>; else goto <D.4486>;
  <D.4485>:
  D.4487 = h (w);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4488>;
  <D.4486>:
  D.4487 = w + 3;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4488>;
  <D.4484>:
  D.4487 = w;
  goto <D.4488>;
  <D.4488>:
  return D.4487;
}



;; Function w2 (w2, funcdef_no=1, decl_uid=4474, cgraph_uid=2, symbol_order=1)

unsigned int w2 (unsigned int a, int f, unsigned int b)
{
  unsigned int w;
  unsigned int t;
  unsigned int x;
  unsigned int D.4496;

  if (f > 0) goto <D.4489>; else goto <D.4490>;
  <D.4489>:
  x = 5;
  goto <D.4491>;
  <D.4490>:
  x = h (b);
  <D.4491>:
  t = -a;
  w = t * x;
  if (b > 10) goto <D.4492>; else goto <D.4493>;
  <D.4492>:
  if (x == 5) goto <D.4494>; else goto <D.4495>;
  <D.4494>:
  D.4496 = h (w);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4497>;
  <D.4495>:
  D.4496 = w + 3;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4497>;
  <D.4493>:
  D.4496 = w;
  goto <D.4497>;
  <D.4497>:
  return D.4496;
}


