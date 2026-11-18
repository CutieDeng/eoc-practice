
;; Function on_load (on_load, funcdef_no=1, decl_uid=3607, cgraph_uid=2, symbol_order=3)

__attribute__((constructor))
void on_load ()
{
  state.0_1 = state;
  if (state.0_1 == 0) goto <D.3623>; else goto <D.3624>;
  <D.3623>:
  _2 = pick (&slot);
  _3 = _2 + 1;
  state = _3;
  <D.3624>:
  return;
}



;; Function pick (pick, funcdef_no=0, decl_uid=3611, cgraph_uid=1, symbol_order=2)

int pick (int * p)
{
  int D.3627;

  _1 = *p;
  if (_1 != 0) goto <D.3625>; else goto <D.3626>;
  <D.3625>:
  D.3627 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3628>;
  <D.3626>:
  *p = 2;
  D.3627 = 0;
  goto <D.3628>;
  <D.3628>:
  return D.3627;
}



;; Function on_unload (on_unload, funcdef_no=2, decl_uid=3609, cgraph_uid=3, symbol_order=4)

__attribute__((destructor))
void on_unload ()
{
  state = 0;
  return;
}



;; Function get_state (get_state, funcdef_no=3, decl_uid=3620, cgraph_uid=4, symbol_order=5)

int get_state ()
{
  int D.3629;

  D.3629 = state;
  goto <D.3630>;
  <D.3630>:
  return D.3629;
}



;; Function _sub_I_65535_0 (_sub_I_65535_0, funcdef_no=4, decl_uid=3641, cgraph_uid=5, symbol_order=6)

void _sub_I_65535_0 ()
{
  __cxa_atexit (on_unload, 0B, &__dso_handle);
  return;
}



;; Function _sub_I_65535_1 (_sub_I_65535_1, funcdef_no=5, decl_uid=3643, cgraph_uid=6, symbol_order=7)

void _sub_I_65535_1 ()
{
  on_load ();
  _sub_I_65535_0 ();
  return;
}


