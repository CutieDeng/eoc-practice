
;; Function on_unload (on_unload, funcdef_no=2, decl_uid=4466, cgraph_uid=5, symbol_order=4) (executed once)

__attribute__((destructor))
void on_unload ()
{
  <bb 2> [local count: 1073741824]:
  state = 0;
  return;

}



;; Function get_state (get_state, funcdef_no=3, decl_uid=4477, cgraph_uid=6, symbol_order=5)

int get_state ()
{
  int _2;

  <bb 2> [local count: 1073741824]:
  _2 = state;
  return _2;

}



;; Function _sub_I_65535_0 (_sub_I_65535_0, funcdef_no=4, decl_uid=4498, cgraph_uid=7, symbol_order=6)

void _sub_I_65535_0 ()
{
  <bb 2> [local count: 1073741824]:
  __cxa_atexit (on_unload, 0B, &__dso_handle);
  return;

}



;; Function _sub_I_65535_1 (_sub_I_65535_1, funcdef_no=5, decl_uid=4500, cgraph_uid=8, symbol_order=7) (executed once)

void _sub_I_65535_1 ()
{
  int state.0_4;
  int _6;
  int _7;
  int _8;

  <bb 2> [local count: 1073741824]:
  state.0_4 = state;
  if (state.0_4 == 0)
    goto <bb 3>; [33.00%]
  else
    goto <bb 6>; [67.00%]

  <bb 3> [local count: 354334800]:
  _7 = slot;
  if (_7 != 0)
    goto <bb 5>; [34.00%]
  else
    goto <bb 4>; [66.00%]

  <bb 4> [local count: 233860967]:
  slot = 2;

  <bb 5> [local count: 354334800]:
  # _8 = PHI <1(3), 0(4)>
  _6 = _8 + 1;
  state = _6;

  <bb 6> [local count: 1073741824]:
  _sub_I_65535_0 ();
  return;

}


