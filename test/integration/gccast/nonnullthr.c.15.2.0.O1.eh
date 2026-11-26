
;; Function strl (strl, funcdef_no=0, decl_uid=4473, cgraph_uid=1, symbol_order=0)

int strl (char * t, int k)
{
  long unsigned int n;
  int D.4491;

  n = 0;
  if (k != 0) goto <D.4487>; else goto <D.4488>;
  <D.4487>:
  n = strlen (t);
  <D.4488>:
  if (t == 0B) goto <D.4489>; else goto <D.4490>;
  <D.4489>:
  D.4491 = -1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4492>;
  <D.4490>:
  sink (t);
  D.4491 = (int) n;
  goto <D.4492>;
  <D.4492>:
  return D.4491;
}



;; Function pos (pos, funcdef_no=1, decl_uid=4479, cgraph_uid=2, symbol_order=1)

int pos (char * a, char * b, int k)
{
  int D.4497;

  if (k != 0) goto <D.4493>; else goto <D.4494>;
  <D.4493>:
  put2 (a, b);
  <D.4494>:
  if (a == 0B) goto <D.4495>; else goto <D.4496>;
  <D.4495>:
  D.4497 = -2;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4500>;
  <D.4496>:
  if (b == 0B) goto <D.4498>; else goto <D.4499>;
  <D.4498>:
  D.4497 = -1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4500>;
  <D.4499>:
  sink (a);
  D.4497 = 0;
  goto <D.4500>;
  <D.4500>:
  return D.4497;
}



;; Function all (all, funcdef_no=2, decl_uid=4484, cgraph_uid=3, symbol_order=2)

int all (char * a, char * b, int k)
{
  int D.4505;

  if (k != 0) goto <D.4501>; else goto <D.4502>;
  <D.4501>:
  putall (a, b);
  <D.4502>:
  if (a == 0B) goto <D.4503>; else goto <D.4504>;
  <D.4503>:
  D.4505 = -1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4508>;
  <D.4504>:
  if (b == 0B) goto <D.4506>; else goto <D.4507>;
  <D.4506>:
  D.4505 = -2;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4508>;
  <D.4507>:
  sink (b);
  D.4505 = 0;
  goto <D.4508>;
  <D.4508>:
  return D.4505;
}


