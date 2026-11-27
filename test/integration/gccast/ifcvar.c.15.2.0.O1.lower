
;; Function drain (drain, funcdef_no=0, decl_uid=4468, cgraph_uid=1, symbol_order=0)

int drain ()
{
  int ret;
  int D.4490;

  <D.4473>:
  ret = next ();
  _1 = ret == -35;
  _2 = ret == -541478725;
  _3 = _1 | _2;
  if (_3 != 0) goto <D.4471>; else goto <D.4488>;
  <D.4488>:
  if (ret < 0) goto <D.4471>; else goto <D.4489>;
  <D.4489>:
  show (ret);
  goto <D.4473>;
  <D.4471>:
  D.4490 = ret;
  goto <D.4491>;
  <D.4491>:
  return D.4490;
}



;; Function pick (pick, funcdef_no=1, decl_uid=4475, cgraph_uid=2, symbol_order=1)

void pick (int x)
{
  _1 = x == 3;
  _2 = x == -5;
  _3 = _1 | _2;
  if (_3 != 0) goto <D.4492>; else goto <D.4493>;
  <D.4492>:
  if (x > 0) goto <D.4494>; else goto <D.4495>;
  <D.4494>:
  show (x);
  <D.4495>:
  <D.4493>:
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
  _1 = r == -35;
  _2 = r == -7;
  _3 = _1 | _2;
  if (_3 != 0) goto <D.4481>; else goto <D.4496>;
  <D.4496>:
  if (r < 0) goto <D.4497>; else goto <D.4498>;
  <D.4497>:
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4502>;
  <D.4498>:
  <D.4485>:
  r = next ();
  _4 = r == -35;
  _5 = r == -7;
  _6 = _4 | _5;
  if (_6 != 0) goto <D.4483>; else goto <D.4499>;
  <D.4499>:
  if (r < 0) goto <D.4500>; else goto <D.4501>;
  <D.4500>:
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4502>;
  <D.4501>:
  show (r);
  goto <D.4485>;
  <D.4483>:
  bad (r);
  <D.4482>:
  if (r >= 0) goto <D.4486>; else goto <D.4481>;
  <D.4481>:
  <D.4502>:
  return;
}


