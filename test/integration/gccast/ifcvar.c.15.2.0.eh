
;; Function drain (drain, funcdef_no=0, decl_uid=4468, cgraph_uid=1, symbol_order=0)

int drain ()
{
  int ret;
  int D.4492;

  <D.4473>:
  ret = next ();
  if (ret == -35) goto <D.4471>; else goto <D.4488>;
  <D.4488>:
  if (ret == -541478725) goto <D.4471>; else goto <D.4489>;
  <D.4489>:
  if (ret < 0) goto <D.4490>; else goto <D.4491>;
  <D.4490>:
  goto <D.4471>;
  <D.4491>:
  show (ret);
  goto <D.4473>;
  <D.4471>:
  D.4492 = ret;
  goto <D.4493>;
  <D.4493>:
  return D.4492;
}



;; Function pick (pick, funcdef_no=1, decl_uid=4475, cgraph_uid=2, symbol_order=1)

void pick (int x)
{
  if (x == 3) goto <D.4494>; else goto <D.4496>;
  <D.4496>:
  if (x == -5) goto <D.4494>; else goto <D.4495>;
  <D.4494>:
  if (x > 0) goto <D.4497>; else goto <D.4498>;
  <D.4497>:
  show (x);
  <D.4498>:
  <D.4495>:
  return;
}



;; Function guard (guard, funcdef_no=2, decl_uid=4478, cgraph_uid=3, symbol_order=2)

void guard ()
{
  int r;

  r = 0;
  goto <D.4482>;
  <D.4486>:
  r = next ();
  if (r == -35) goto <D.4481>; else goto <D.4499>;
  <D.4499>:
  if (r == -7) goto <D.4481>; else goto <D.4500>;
  <D.4500>:
  if (r < 0) goto <D.4501>; else goto <D.4502>;
  <D.4501>:
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4507>;
  <D.4502>:
  <D.4485>:
  r = next ();
  if (r == -35) goto <D.4483>; else goto <D.4503>;
  <D.4503>:
  if (r == -7) goto <D.4483>; else goto <D.4504>;
  <D.4504>:
  if (r < 0) goto <D.4505>; else goto <D.4506>;
  <D.4505>:
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4507>;
  <D.4506>:
  show (r);
  goto <D.4485>;
  <D.4483>:
  bad (r);
  <D.4482>:
  if (r >= 0) goto <D.4486>; else goto <D.4481>;
  <D.4481>:
  <D.4507>:
  return;
}


