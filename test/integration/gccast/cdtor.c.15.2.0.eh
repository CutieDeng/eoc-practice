
;; Function pick (pick, funcdef_no=0, decl_uid=4468, cgraph_uid=3, symbol_order=2)

int pick (int * p)
{
  int D.4482;

  _1 = *p;
  if (_1 != 0) goto <D.4480>; else goto <D.4481>;
  <D.4480>:
  D.4482 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4483>;
  <D.4481>:
  *p = 2;
  D.4482 = 0;
  goto <D.4483>;
  <D.4483>:
  return D.4482;
}



;; Function on_load (on_load, funcdef_no=1, decl_uid=4464, cgraph_uid=4, symbol_order=3)

__attribute__((constructor))
void on_load ()
{
  state.0_1 = state;
  if (state.0_1 == 0) goto <D.4484>; else goto <D.4485>;
  <D.4484>:
  _2 = pick (&slot);
  _3 = _2 + 1;
  state = _3;
  <D.4485>:
  return;
}



;; Function on_unload (on_unload, funcdef_no=2, decl_uid=4466, cgraph_uid=5, symbol_order=4)

__attribute__((destructor))
void on_unload ()
{
  state = 0;
  return;
}



;; Function get_state (get_state, funcdef_no=3, decl_uid=4477, cgraph_uid=6, symbol_order=5)

int get_state ()
{
  int D.4486;

  D.4486 = state;
  goto <D.4487>;
  <D.4487>:
  return D.4486;
}



;; Function _sub_I_65535_0 (_sub_I_65535_0, funcdef_no=4, decl_uid=4494, cgraph_uid=7, symbol_order=6)

void _sub_I_65535_0 ()
{
  __cxa_atexit (on_unload, 0B, &__dso_handle);
  return;
}



;; Function _sub_I_65535_1 (_sub_I_65535_1, funcdef_no=5, decl_uid=4496, cgraph_uid=8, symbol_order=7)

void _sub_I_65535_1 ()
{
  on_load ();
  _sub_I_65535_0 ();
  return;
}


