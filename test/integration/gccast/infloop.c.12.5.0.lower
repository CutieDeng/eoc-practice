
;; Function serve (serve, funcdef_no=0, decl_uid=3611, cgraph_uid=1, symbol_order=0)

void serve ()
{
  int c;

  <D.3616>:
  c = get ();
  if (c > 10) goto <D.3634>; else goto <D.3635>;
  <D.3634>:
  put (c);
  goto <D.3636>;
  <D.3635>:
  _1 = -c;
  put (_1);
  <D.3636>:
  goto <D.3616>;
}



;; Function either (either, funcdef_no=1, decl_uid=3618, cgraph_uid=2, symbol_order=1)

int either (int n)
{
  int D.3639;

  if (n < 0) goto <D.3637>; else goto <D.3638>;
  <D.3637>:
  D.3639 = get ();
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3642>;
  <D.3638>:
  <D.3622>:
  _1 = ready (n);
  if (_1 != 0) goto <D.3640>; else goto <D.3641>;
  <D.3640>:
  put (n);
  <D.3641>:
  n = n + 1;
  goto <D.3622>;
  <D.3642>:
  return D.3639;
}



;; Function nested (nested, funcdef_no=2, decl_uid=3624, cgraph_uid=3, symbol_order=2)

void nested (int n)
{
  int i;

  <D.3632>:
  i = 0;
  goto <D.3630>;
  <D.3631>:
  i = i + 1;
  <D.3630>:
  if (i < n) goto <D.3643>; else goto <D.3629>;
  <D.3643>:
  _1 = ready (i);
  if (_1 != 0) goto <D.3631>; else goto <D.3629>;
  <D.3629>:
  if (i > 3) goto <D.3644>; else goto <D.3645>;
  <D.3644>:
  put (i);
  goto <D.3646>;
  <D.3645>:
  put (n);
  <D.3646>:
  goto <D.3632>;
}


