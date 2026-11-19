
;; Function vrphi (vrphi, funcdef_no=0, decl_uid=3611, cgraph_uid=1, symbol_order=0)

int vrphi (int a)
{
  int ret;
  int D.3622;

  ret = op (a);
  if (ret < 0) goto <D.3616>; else goto <D.3617>;
  <D.3616>:
  // predicted unlikely by goto predictor.
  goto end;
  <D.3617>:
  _1 = a + 1;
  ret = op (_1);
  if (ret < 0) goto <D.3618>; else goto <D.3619>;
  <D.3618>:
  // predicted unlikely by goto predictor.
  goto end;
  <D.3619>:
  _2 = a + 2;
  ret = op (_2);
  if (ret < 0) goto <D.3620>; else goto <D.3621>;
  <D.3620>:
  // predicted unlikely by goto predictor.
  goto end;
  <D.3621>:
  D.3622 = 0;
  goto <D.3627>;
  end:
  fin ();
  if (ret < 0) goto <D.3623>; else goto <D.3624>;
  <D.3623>:
  if (ret != -541478725) goto <D.3625>; else goto <D.3626>;
  <D.3625>:
  report (ret);
  <D.3626>:
  <D.3624>:
  D.3622 = 1;
  goto <D.3627>;
  <D.3627>:
  return D.3622;
}


