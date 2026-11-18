
;; Function setup (setup, funcdef_no=1, decl_uid=3612, cgraph_uid=2, symbol_order=3)

__attribute__((constructor))
void setup ()
{
  ready.0_1 = ready;
  if (ready.0_1 == 0) goto <D.3635>; else goto <D.3636>;
  <D.3635>:
  count.1_2 = count;
  _3 = fill (count.1_2);
  ready = _3;
  <D.3636>:
  return;
}



;; Function fill (fill, funcdef_no=0, decl_uid=3616, cgraph_uid=1, symbol_order=2)

int fill (int n)
{
  const char * v;
  int i;
  int ok;
  int D.3641;
  const char * iftmp.2;

  ok = 1;
  i = 0;
  goto <D.3624>;
  <D.3623>:
  v = lookup (i);
  if (v != 0B) goto <D.3638>; else goto <D.3639>;
  <D.3638>:
  iftmp.2 = copy (v);
  goto <D.3640>;
  <D.3639>:
  iftmp.2 = 0B;
  <D.3640>:
  table.3_1 = table;
  _2 = (long unsigned int) i;
  _3 = _2 * 8;
  _4 = table.3_1 + _3;
  *_4 = iftmp.2;
  table.4_5 = table;
  _6 = (long unsigned int) i;
  _7 = _6 * 8;
  _8 = table.4_5 + _7;
  _9 = *_8;
  _10 = _9 != 0B;
  _11 = (int) _10;
  ok = ok & _11;
  i = i + 1;
  <D.3624>:
  if (i < n) goto <D.3623>; else goto <D.3621>;
  <D.3621>:
  D.3641 = ok;
  goto <D.3642>;
  <D.3642>:
  return D.3641;
}



;; Function teardown (teardown, funcdef_no=2, decl_uid=3614, cgraph_uid=3, symbol_order=4)

__attribute__((destructor))
void teardown ()
{
  ready = 0;
  return;
}



;; Function is_ready (is_ready, funcdef_no=3, decl_uid=3632, cgraph_uid=4, symbol_order=5)

int is_ready ()
{
  int D.3643;

  D.3643 = ready;
  goto <D.3644>;
  <D.3644>:
  return D.3643;
}



;; Function _sub_I_65535_0 (_sub_I_65535_0, funcdef_no=4, decl_uid=3655, cgraph_uid=7, symbol_order=9)

void _sub_I_65535_0 ()
{
  __cxa_atexit (teardown, 0B, &__dso_handle);
  return;
}



;; Function _sub_I_65535_1 (_sub_I_65535_1, funcdef_no=5, decl_uid=3657, cgraph_uid=8, symbol_order=10)

void _sub_I_65535_1 ()
{
  setup ();
  _sub_I_65535_0 ();
  return;
}


