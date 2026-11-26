
;; Function strl (strl, funcdef_no=0, decl_uid=3616, cgraph_uid=1, symbol_order=0)

int strl (char * t, int k)
{
  long unsigned int n;
  int D.3634;

  n = 0;
  if (k != 0) goto <D.3630>; else goto <D.3631>;
  <D.3630>:
  n = strlen (t);
  <D.3631>:
  if (t == 0B) goto <D.3632>; else goto <D.3633>;
  <D.3632>:
  D.3634 = -1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3635>;
  <D.3633>:
  sink (t);
  D.3634 = (int) n;
  goto <D.3635>;
  <D.3635>:
  return D.3634;
}



;; Function pos (pos, funcdef_no=1, decl_uid=3622, cgraph_uid=2, symbol_order=1)

int pos (char * a, char * b, int k)
{
  int D.3640;

  if (k != 0) goto <D.3636>; else goto <D.3637>;
  <D.3636>:
  put2 (a, b);
  <D.3637>:
  if (a == 0B) goto <D.3638>; else goto <D.3639>;
  <D.3638>:
  D.3640 = -2;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3643>;
  <D.3639>:
  if (b == 0B) goto <D.3641>; else goto <D.3642>;
  <D.3641>:
  D.3640 = -1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3643>;
  <D.3642>:
  sink (a);
  D.3640 = 0;
  goto <D.3643>;
  <D.3643>:
  return D.3640;
}



;; Function all (all, funcdef_no=2, decl_uid=3627, cgraph_uid=3, symbol_order=2)

int all (char * a, char * b, int k)
{
  int D.3648;

  if (k != 0) goto <D.3644>; else goto <D.3645>;
  <D.3644>:
  putall (a, b);
  <D.3645>:
  if (a == 0B) goto <D.3646>; else goto <D.3647>;
  <D.3646>:
  D.3648 = -1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3651>;
  <D.3647>:
  if (b == 0B) goto <D.3649>; else goto <D.3650>;
  <D.3649>:
  D.3648 = -2;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3651>;
  <D.3650>:
  sink (b);
  D.3648 = 0;
  goto <D.3651>;
  <D.3651>:
  return D.3648;
}


