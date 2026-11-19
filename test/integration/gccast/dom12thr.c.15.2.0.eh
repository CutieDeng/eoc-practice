
;; Function f_gt (f_gt, funcdef_no=0, decl_uid=4464, cgraph_uid=1, symbol_order=0)

int f_gt (int k)
{
  int r;
  int D.4482;
  int D.4481;

  if (k > 3) goto <D.4476>; else goto <D.4477>;
  <D.4476>:
  r = g (1);
  goto <D.4478>;
  <D.4477>:
  r = g (2);
  <D.4478>:
  if (k > 5) goto <D.4479>; else goto <D.4480>;
  <D.4479>:
  D.4481 = g (3);
  r = D.4481 + r;
  <D.4480>:
  D.4482 = r;
  goto <D.4483>;
  <D.4483>:
  return D.4482;
}



;; Function f_uns (f_uns, funcdef_no=1, decl_uid=4468, cgraph_uid=2, symbol_order=1)

int f_uns (unsigned int u)
{
  int r;
  int D.4490;
  int D.4489;

  if (u <= 9) goto <D.4484>; else goto <D.4485>;
  <D.4484>:
  r = g (4);
  goto <D.4486>;
  <D.4485>:
  r = g (5);
  <D.4486>:
  if (u > 20) goto <D.4487>; else goto <D.4488>;
  <D.4487>:
  D.4489 = g (6);
  r = D.4489 + r;
  <D.4488>:
  D.4490 = r;
  goto <D.4491>;
  <D.4491>:
  return D.4490;
}



;; Function f_eq (f_eq, funcdef_no=2, decl_uid=4472, cgraph_uid=3, symbol_order=2)

int f_eq (int k)
{
  int r;
  int D.4498;
  int D.4497;

  if (k > 99) goto <D.4492>; else goto <D.4493>;
  <D.4492>:
  r = g (7);
  goto <D.4494>;
  <D.4493>:
  r = g (8);
  <D.4494>:
  if (k == 50) goto <D.4495>; else goto <D.4496>;
  <D.4495>:
  D.4497 = g (9);
  r = D.4497 + r;
  <D.4496>:
  D.4498 = r;
  goto <D.4499>;
  <D.4499>:
  return D.4498;
}


