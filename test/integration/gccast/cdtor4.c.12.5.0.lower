
;; Function on_load (on_load, funcdef_no=0, decl_uid=3606, cgraph_uid=1, symbol_order=1)

__attribute__((constructor))
void on_load ()
{
  state = 1;
  return;
}



;; Function on_unload (on_unload, funcdef_no=1, decl_uid=3608, cgraph_uid=2, symbol_order=2)

__attribute__((destructor))
void on_unload ()
{
  state = 0;
  return;
}



;; Function get_state (get_state, funcdef_no=2, decl_uid=3616, cgraph_uid=3, symbol_order=3)

int get_state ()
{
  int D.3619;

  D.3619 = state;
  goto <D.3620>;
  <D.3620>:
  return D.3619;
}



;; Function _sub_I_65535_0 (_sub_I_65535_0, funcdef_no=3, decl_uid=3626, cgraph_uid=4, symbol_order=4)

void _sub_I_65535_0 ()
{
  __cxa_atexit (on_unload, 0B, &__dso_handle);
  return;
}



;; Function _sub_I_65535_1 (_sub_I_65535_1, funcdef_no=4, decl_uid=3628, cgraph_uid=5, symbol_order=5)

void _sub_I_65535_1 ()
{
  on_load ();
  _sub_I_65535_0 ();
  return;
}


