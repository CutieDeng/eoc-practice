
;; Function drain (drain, funcdef_no=0, decl_uid=3611, cgraph_uid=1, symbol_order=0)

int drain ()
{
  int ret;
  int D.3633;

  <D.3616>:
  ret = next ();
  _1 = ret == -35;
  _2 = ret == -541478725;
  _3 = _1 | _2;
  if (_3 != 0) goto <D.3614>; else goto <D.3631>;
  <D.3631>:
  if (ret < 0) goto <D.3614>; else goto <D.3632>;
  <D.3632>:
  show (ret);
  goto <D.3616>;
  <D.3614>:
  D.3633 = ret;
  goto <D.3634>;
  <D.3634>:
  return D.3633;
}



;; Function pick (pick, funcdef_no=1, decl_uid=3618, cgraph_uid=2, symbol_order=1)

void pick (int x)
{
  _1 = x == 3;
  _2 = x == -5;
  _3 = _1 | _2;
  if (_3 != 0) goto <D.3635>; else goto <D.3636>;
  <D.3635>:
  if (x > 0) goto <D.3637>; else goto <D.3638>;
  <D.3637>:
  show (x);
  <D.3638>:
  <D.3636>:
  return;
}



;; Function guard (guard, funcdef_no=2, decl_uid=3621, cgraph_uid=3, symbol_order=2)

void guard ()
{
  int r;

  r = 0;
  goto <D.3625>;
  <D.3629>:
  r = next ();
  _1 = r == -35;
  _2 = r == -7;
  _3 = _1 | _2;
  if (_3 != 0) goto <D.3624>; else goto <D.3639>;
  <D.3639>:
  if (r < 0) goto <D.3640>; else goto <D.3641>;
  <D.3640>:
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3645>;
  <D.3641>:
  <D.3628>:
  r = next ();
  _4 = r == -35;
  _5 = r == -7;
  _6 = _4 | _5;
  if (_6 != 0) goto <D.3626>; else goto <D.3642>;
  <D.3642>:
  if (r < 0) goto <D.3643>; else goto <D.3644>;
  <D.3643>:
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3645>;
  <D.3644>:
  show (r);
  goto <D.3628>;
  <D.3626>:
  bad (r);
  <D.3625>:
  if (r >= 0) goto <D.3629>; else goto <D.3624>;
  <D.3624>:
  <D.3645>:
  return;
}


