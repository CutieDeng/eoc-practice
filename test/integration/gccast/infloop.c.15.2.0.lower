
;; Function serve (serve, funcdef_no=0, decl_uid=4468, cgraph_uid=1, symbol_order=0)

void serve ()
{
  int c;

  <D.4473>:
  c = get ();
  if (c > 10) goto <D.4491>; else goto <D.4492>;
  <D.4491>:
  put (c);
  goto <D.4493>;
  <D.4492>:
  _1 = -c;
  put (_1);
  <D.4493>:
  goto <D.4473>;
}



;; Function either (either, funcdef_no=1, decl_uid=4475, cgraph_uid=2, symbol_order=1)

int either (int n)
{
  int D.4496;

  if (n < 0) goto <D.4494>; else goto <D.4495>;
  <D.4494>:
  D.4496 = get ();
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4499>;
  <D.4495>:
  <D.4479>:
  _1 = ready (n);
  if (_1 != 0) goto <D.4497>; else goto <D.4498>;
  <D.4497>:
  put (n);
  <D.4498>:
  n = n + 1;
  goto <D.4479>;
  <D.4499>:
  return D.4496;
}



;; Function nested (nested, funcdef_no=2, decl_uid=4481, cgraph_uid=3, symbol_order=2)

void nested (int n)
{
  int i;

  <D.4489>:
  i = 0;
  goto <D.4487>;
  <D.4488>:
  i = i + 1;
  <D.4487>:
  if (i < n) goto <D.4500>; else goto <D.4486>;
  <D.4500>:
  _1 = ready (i);
  if (_1 != 0) goto <D.4488>; else goto <D.4486>;
  <D.4486>:
  if (i > 3) goto <D.4501>; else goto <D.4502>;
  <D.4501>:
  put (i);
  goto <D.4503>;
  <D.4502>:
  put (n);
  <D.4503>:
  goto <D.4489>;
}


