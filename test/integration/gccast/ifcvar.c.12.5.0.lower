
;; Function drain (drain, funcdef_no=0, decl_uid=3611, cgraph_uid=1, symbol_order=0)

int drain ()
{
  int ret;
  int D.3635;

  <D.3616>:
  ret = next ();
  if (ret == -35) goto <D.3614>; else goto <D.3631>;
  <D.3631>:
  if (ret == -541478725) goto <D.3614>; else goto <D.3632>;
  <D.3632>:
  if (ret < 0) goto <D.3633>; else goto <D.3634>;
  <D.3633>:
  goto <D.3614>;
  <D.3634>:
  show (ret);
  goto <D.3616>;
  <D.3614>:
  D.3635 = ret;
  goto <D.3636>;
  <D.3636>:
  return D.3635;
}



;; Function pick (pick, funcdef_no=1, decl_uid=3618, cgraph_uid=2, symbol_order=1)

void pick (int x)
{
  if (x == 3) goto <D.3637>; else goto <D.3639>;
  <D.3639>:
  if (x == -5) goto <D.3637>; else goto <D.3638>;
  <D.3637>:
  if (x > 0) goto <D.3640>; else goto <D.3641>;
  <D.3640>:
  show (x);
  <D.3641>:
  <D.3638>:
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
  if (r == -35) goto <D.3624>; else goto <D.3642>;
  <D.3642>:
  if (r == -7) goto <D.3624>; else goto <D.3643>;
  <D.3643>:
  if (r < 0) goto <D.3644>; else goto <D.3645>;
  <D.3644>:
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3650>;
  <D.3645>:
  <D.3628>:
  r = next ();
  if (r == -35) goto <D.3626>; else goto <D.3646>;
  <D.3646>:
  if (r == -7) goto <D.3626>; else goto <D.3647>;
  <D.3647>:
  if (r < 0) goto <D.3648>; else goto <D.3649>;
  <D.3648>:
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3650>;
  <D.3649>:
  show (r);
  goto <D.3628>;
  <D.3626>:
  bad (r);
  <D.3625>:
  if (r >= 0) goto <D.3629>; else goto <D.3624>;
  <D.3624>:
  <D.3650>:
  return;
}


