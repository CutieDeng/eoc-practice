
;; Function f (f, funcdef_no=0, decl_uid=4466, cgraph_uid=1, symbol_order=0)

int f (int n)
{
  int j;
  int i;
  int s;
  int D.4485;

  s = 0;
  i = 0;
  goto <D.4483>;
  <D.4482>:
  _1 = get ();
  switch (_1) <default: <D.4474>, case 1: <D.4470>, case 2: <D.4471>, case 3: <D.4473>>
  <D.4470>:
  s = s + 1;
  goto <D.4477>;
  <D.4471>:
  j = 0;
  goto <D.4481>;
  <D.4480>:
  use (j);
  j = j + 1;
  <D.4481>:
  if (j < i) goto <D.4480>; else goto <D.4478>;
  <D.4478>:
  goto <D.4477>;
  <D.4473>:
  s = s + -2;
  goto <D.4477>;
  <D.4474>:
  // predicted unlikely by continue predictor.
  goto <D.4476>;
  <D.4477>:
  <D.4476>:
  i = i + 1;
  <D.4483>:
  if (i < n) goto <D.4482>; else goto <D.4475>;
  <D.4475>:
  D.4485 = s;
  goto <D.4486>;
  <D.4486>:
  return D.4485;
}


