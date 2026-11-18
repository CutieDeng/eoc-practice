
;; Function fill (fill, funcdef_no=0, decl_uid=4473, cgraph_uid=3, symbol_order=2)

int fill (int n)
{
  const char * v;
  int i;
  int ok;
  int D.4496;
  const char * iftmp.0;

  ok = 1;
  i = 0;
  goto <D.4481>;
  <D.4480>:
  v = lookup (i);
  if (v != 0B) goto <D.4493>; else goto <D.4494>;
  <D.4493>:
  iftmp.0 = copy (v);
  goto <D.4495>;
  <D.4494>:
  iftmp.0 = 0B;
  <D.4495>:
  table.1_1 = table;
  _2 = (long unsigned int) i;
  _3 = _2 * 8;
  _4 = table.1_1 + _3;
  *_4 = iftmp.0;
  table.2_5 = table;
  _6 = (long unsigned int) i;
  _7 = _6 * 8;
  _8 = table.2_5 + _7;
  _9 = *_8;
  _10 = _9 != 0B;
  _11 = (int) _10;
  ok = ok & _11;
  i = i + 1;
  <D.4481>:
  if (i < n) goto <D.4480>; else goto <D.4478>;
  <D.4478>:
  D.4496 = ok;
  goto <D.4497>;
  <D.4497>:
  return D.4496;
}



;; Function setup (setup, funcdef_no=1, decl_uid=4469, cgraph_uid=4, symbol_order=3)

__attribute__((constructor))
void setup ()
{
  ready.3_1 = ready;
  if (ready.3_1 == 0) goto <D.4498>; else goto <D.4499>;
  <D.4498>:
  count.4_2 = count;
  _3 = fill (count.4_2);
  ready = _3;
  <D.4499>:
  return;
}



;; Function teardown (teardown, funcdef_no=2, decl_uid=4471, cgraph_uid=5, symbol_order=4)

__attribute__((destructor))
void teardown ()
{
  ready = 0;
  return;
}



;; Function is_ready (is_ready, funcdef_no=3, decl_uid=4489, cgraph_uid=6, symbol_order=5)

int is_ready ()
{
  int D.4500;

  D.4500 = ready;
  goto <D.4501>;
  <D.4501>:
  return D.4500;
}



;; Function _sub_I_65535_0 (_sub_I_65535_0, funcdef_no=4, decl_uid=4508, cgraph_uid=10, symbol_order=9)

void _sub_I_65535_0 ()
{
  __cxa_atexit (teardown, 0B, &__dso_handle);
  return;
}



;; Function _sub_I_65535_1 (_sub_I_65535_1, funcdef_no=5, decl_uid=4510, cgraph_uid=11, symbol_order=10)

void _sub_I_65535_1 ()
{
  setup ();
  _sub_I_65535_0 ();
  return;
}


