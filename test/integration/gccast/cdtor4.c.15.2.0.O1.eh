
;; Function on_load (on_load, funcdef_no=0, decl_uid=4463, cgraph_uid=2, symbol_order=1)

__attribute__((constructor))
void on_load ()
{
  state = 1;
  return;
}



;; Function on_unload (on_unload, funcdef_no=1, decl_uid=4465, cgraph_uid=3, symbol_order=2)

__attribute__((destructor))
void on_unload ()
{
  state = 0;
  return;
}



;; Function get_state (get_state, funcdef_no=2, decl_uid=4473, cgraph_uid=4, symbol_order=3)

int get_state ()
{
  int D.4476;

  D.4476 = state;
  goto <D.4477>;
  <D.4477>:
  return D.4476;
}



;; Function _sub_I_65535_0 (_sub_I_65535_0, funcdef_no=3, decl_uid=4486, cgraph_uid=5, symbol_order=4)

void _sub_I_65535_0 ()
{
  __cxa_atexit (on_unload, 0B, &__dso_handle);
  return;
}



;; Function _sub_I_65535_1 (_sub_I_65535_1, funcdef_no=4, decl_uid=4488, cgraph_uid=6, symbol_order=5)

void _sub_I_65535_1 ()
{
  on_load ();
  _sub_I_65535_0 ();
  return;
}


