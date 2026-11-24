
;; Function a_strong (a_strong, funcdef_no=0, decl_uid=3614, cgraph_uid=1, symbol_order=0)

int a_strong (int a)
{
  int D.3632;

  strong_fn.0_1 = (long unsigned int) strong_fn;
  if (strong_fn.0_1 != 0) goto <D.3630>; else goto <D.3631>;
  <D.3630>:
  D.3632 = strong_fn (a);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3633>;
  <D.3631>:
  D.3632 = 1;
  goto <D.3633>;
  <D.3633>:
  return D.3632;
}



;; Function a_weak (a_weak, funcdef_no=1, decl_uid=3617, cgraph_uid=2, symbol_order=1)

int a_weak (int a)
{
  int D.3636;

  weak_fn.1_1 = (long unsigned int) weak_fn;
  if (weak_fn.1_1 != 0) goto <D.3634>; else goto <D.3635>;
  <D.3634>:
  D.3636 = weak_fn (a);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3637>;
  <D.3635>:
  D.3636 = 1;
  goto <D.3637>;
  <D.3637>:
  return D.3636;
}



;; Function a_svar (a_svar, funcdef_no=2, decl_uid=3620, cgraph_uid=3, symbol_order=2)

int a_svar ()
{
  int D.3640;

  if (&strong_var == 0B) goto <D.3638>; else goto <D.3639>;
  <D.3638>:
  D.3640 = 0;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3641>;
  <D.3639>:
  D.3640 = strong_var;
  goto <D.3641>;
  <D.3641>:
  return D.3640;
}



;; Function a_wvar (a_wvar, funcdef_no=3, decl_uid=3623, cgraph_uid=4, symbol_order=3)

int a_wvar ()
{
  int D.3644;

  if (&weak_var == 0B) goto <D.3642>; else goto <D.3643>;
  <D.3642>:
  D.3644 = 0;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3645>;
  <D.3643>:
  D.3644 = weak_var;
  goto <D.3645>;
  <D.3645>:
  return D.3644;
}



;; Function a_local (a_local, funcdef_no=4, decl_uid=3626, cgraph_uid=5, symbol_order=4)

int a_local (int a)
{
  int loc;
  int D.3648;

  loc = a;
  sink (&loc);
  if (1 != 0) goto <D.3646>; else goto <D.3647>;
  <D.3646>:
  D.3648 = loc;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3650>;
  <D.3647>:
  D.3648 = -1;
  goto <D.3650>;
  <D.3650>:
  loc = {CLOBBER(eol)};
  goto <D.3649>;
  <D.3649>:
  return D.3648;
}


