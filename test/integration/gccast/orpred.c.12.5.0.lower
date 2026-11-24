
;; Function run (run, funcdef_no=0, decl_uid=3620, cgraph_uid=1, symbol_order=0)

int run (int vc, int ac)
{
  int have_a;
  int have_v;
  int D.3643;

  have_v = 0;
  have_a = 0;
  if (vc != 0) goto <D.3628>; else goto <D.3629>;
  <D.3628>:
  add_v ();
  have_v = 1;
  <D.3629>:
  if (ac != 0) goto <D.3630>; else goto <D.3631>;
  <D.3630>:
  add_a ();
  have_a = 1;
  <D.3631>:
  if (have_v != 0) goto <D.3632>; else goto <D.3633>;
  <D.3632>:
  open_v ();
  <D.3633>:
  if (have_a != 0) goto <D.3634>; else goto <D.3635>;
  <D.3634>:
  open_a ();
  <D.3635>:
  goto <D.3625>;
  <D.3626>:
  if (have_v != 0) goto <D.3636>; else goto <D.3637>;
  <D.3636>:
  have_v = pick_v ();
  goto <D.3638>;
  <D.3637>:
  have_a = pick_a ();
  <D.3638>:
  <D.3625>:
  _1 = have_v | have_a;
  if (_1 != 0) goto <D.3626>; else goto <D.3624>;
  <D.3624>:
  if (have_v != 0) goto <D.3639>; else goto <D.3640>;
  <D.3639>:
  fin (1);
  <D.3640>:
  if (have_a != 0) goto <D.3641>; else goto <D.3642>;
  <D.3641>:
  fin (2);
  <D.3642>:
  D.3643 = 0;
  goto <D.3644>;
  <D.3644>:
  return D.3643;
}


