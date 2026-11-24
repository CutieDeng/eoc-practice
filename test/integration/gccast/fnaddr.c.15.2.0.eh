
;; Function a_strong (a_strong, funcdef_no=0, decl_uid=4471, cgraph_uid=1, symbol_order=0)

int a_strong (int a)
{
  int D.4489;

  strong_fn.0_1 = (long unsigned int) strong_fn;
  if (strong_fn.0_1 != 0) goto <D.4487>; else goto <D.4488>;
  <D.4487>:
  D.4489 = strong_fn (a);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4490>;
  <D.4488>:
  D.4489 = 1;
  goto <D.4490>;
  <D.4490>:
  return D.4489;
}



;; Function a_weak (a_weak, funcdef_no=1, decl_uid=4474, cgraph_uid=2, symbol_order=1)

int a_weak (int a)
{
  int D.4493;

  weak_fn.1_1 = (long unsigned int) weak_fn;
  if (weak_fn.1_1 != 0) goto <D.4491>; else goto <D.4492>;
  <D.4491>:
  D.4493 = weak_fn (a);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4494>;
  <D.4492>:
  D.4493 = 1;
  goto <D.4494>;
  <D.4494>:
  return D.4493;
}



;; Function a_svar (a_svar, funcdef_no=2, decl_uid=4477, cgraph_uid=3, symbol_order=2)

int a_svar ()
{
  int D.4497;

  if (&strong_var == 0B) goto <D.4495>; else goto <D.4496>;
  <D.4495>:
  D.4497 = 0;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4498>;
  <D.4496>:
  D.4497 = strong_var;
  goto <D.4498>;
  <D.4498>:
  return D.4497;
}



;; Function a_wvar (a_wvar, funcdef_no=3, decl_uid=4480, cgraph_uid=4, symbol_order=3)

int a_wvar ()
{
  int D.4501;

  if (&weak_var == 0B) goto <D.4499>; else goto <D.4500>;
  <D.4499>:
  D.4501 = 0;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4502>;
  <D.4500>:
  D.4501 = weak_var;
  goto <D.4502>;
  <D.4502>:
  return D.4501;
}



;; Function a_local (a_local, funcdef_no=4, decl_uid=4483, cgraph_uid=5, symbol_order=4)

int a_local (int a)
{
  int loc;
  int D.4505;

  loc = a;
  sink (&loc);
  if (1 != 0) goto <D.4503>; else goto <D.4504>;
  <D.4503>:
  D.4505 = loc;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4507>;
  <D.4504>:
  D.4505 = -1;
  goto <D.4507>;
  <D.4507>:
  loc = {CLOBBER(eos)};
  goto <D.4506>;
  <D.4506>:
  return D.4505;
}


