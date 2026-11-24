
;; Function run (run, funcdef_no=0, decl_uid=4477, cgraph_uid=1, symbol_order=0)

int run (int vc, int ac)
{
  int have_a;
  int have_v;
  int D.4500;

  have_v = 0;
  have_a = 0;
  if (vc != 0) goto <D.4485>; else goto <D.4486>;
  <D.4485>:
  add_v ();
  have_v = 1;
  <D.4486>:
  if (ac != 0) goto <D.4487>; else goto <D.4488>;
  <D.4487>:
  add_a ();
  have_a = 1;
  <D.4488>:
  if (have_v != 0) goto <D.4489>; else goto <D.4490>;
  <D.4489>:
  open_v ();
  <D.4490>:
  if (have_a != 0) goto <D.4491>; else goto <D.4492>;
  <D.4491>:
  open_a ();
  <D.4492>:
  goto <D.4482>;
  <D.4483>:
  if (have_v != 0) goto <D.4493>; else goto <D.4494>;
  <D.4493>:
  have_v = pick_v ();
  goto <D.4495>;
  <D.4494>:
  have_a = pick_a ();
  <D.4495>:
  <D.4482>:
  _1 = have_v | have_a;
  if (_1 != 0) goto <D.4483>; else goto <D.4481>;
  <D.4481>:
  if (have_v != 0) goto <D.4496>; else goto <D.4497>;
  <D.4496>:
  fin (1);
  <D.4497>:
  if (have_a != 0) goto <D.4498>; else goto <D.4499>;
  <D.4498>:
  fin (2);
  <D.4499>:
  D.4500 = 0;
  goto <D.4501>;
  <D.4501>:
  return D.4500;
}


