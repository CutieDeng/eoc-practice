
;; Function bump (bump, funcdef_no=0, decl_uid=4467, cgraph_uid=2, symbol_order=1)

__attribute__((noinline))
void bump (int * p)
{
  int _1;
  int _2;

  <bb 2> [local count: 1073741824]:
  _1 = *p_4(D);
  _2 = _1 + 1;
  *p_4(D) = _2;
  return;

}



;; Function set_box (set_box, funcdef_no=1, decl_uid=4471, cgraph_uid=3, symbol_order=2)

__attribute__((noinline))
void set_box (int * * b, int n)
{
  long unsigned int _1;
  long unsigned int _2;
  int * _3;

  <bb 2> [local count: 1073741824]:
  _1 = (long unsigned int) n_4(D);
  _2 = _1 * 4;
  _3 = (int *) _2;
  *b_6(D) = _3;
  return;

}



;; Function set_glob (set_glob, funcdef_no=3, decl_uid=4477, cgraph_uid=5, symbol_order=4)

__attribute__((noinline))
void set_glob (int * p)
{
  <bb 2> [local count: 1073741824]:
  *p_2(D) = 2;
  g_flag = 1;
  return;

}



;; Function set_ext (set_ext, funcdef_no=2, decl_uid=4474, cgraph_uid=4, symbol_order=3)

__attribute__((noinline))
void set_ext (int * p)
{
  <bb 2> [local count: 1073741824]:
  *p_2(D) = 2;
  ext (0B);
  return;

}



;; Function local_then_ext (local_then_ext, funcdef_no=4, decl_uid=4480, cgraph_uid=6, symbol_order=5)

int local_then_ext (int n)
{
  int v;
  int _6;

  <bb 2> [local count: 1073741824]:
  v = n_2(D);
  bump (&v);
  ext (&v);
  _6 = v;
  v ={v} {CLOBBER(eos)};
  return _6;

}



;; Function local_then_ext_flags (local_then_ext_flags, funcdef_no=5, decl_uid=4485, cgraph_uid=7, symbol_order=6)

int local_then_ext_flags (int n, int * q)
{
  int v;
  int _1;
  int v.0_2;
  int _9;

  <bb 2> [local count: 1073741824]:
  v = n_4(D);
  bump (&v);
  ext (&v);
  _1 = *q_8(D);
  v.0_2 = v;
  _9 = _1 + v.0_2;
  v ={v} {CLOBBER(eos)};
  return _9;

}



;; Function ext_then_local (ext_then_local, funcdef_no=6, decl_uid=4489, cgraph_uid=8, symbol_order=7)

int ext_then_local (int n)
{
  int v;
  int _6;

  <bb 2> [local count: 1073741824]:
  v = n_2(D);
  ext (&v);
  bump (&v);
  _6 = v;
  v ={v} {CLOBBER(eos)};
  return _6;

}



;; Function ext_only (ext_only, funcdef_no=7, decl_uid=4493, cgraph_uid=9, symbol_order=8)

int ext_only (int n)
{
  int v;
  int _6;

  <bb 2> [local count: 1073741824]:
  v = n_2(D);
  ext (&v);
  ext (0B);
  _6 = v;
  v ={v} {CLOBBER(eos)};
  return _6;

}



;; Function collapsed_callee (collapsed_callee, funcdef_no=8, decl_uid=4497, cgraph_uid=10, symbol_order=9)

int collapsed_callee (int n)
{
  int v;

  <bb 2> [local count: 1073741824]:
  set_ext (&v);
  v ={v} {CLOBBER(eos)};
  return n_3(D);

}



;; Function global_callee (global_callee, funcdef_no=9, decl_uid=4501, cgraph_uid=11, symbol_order=10)

int global_callee (int n)
{
  int v;

  <bb 2> [local count: 1073741824]:
  set_glob (&v);
  v ={v} {CLOBBER(eos)};
  return n_3(D);

}



;; Function box_calls (box_calls, funcdef_no=10, decl_uid=4505, cgraph_uid=12, symbol_order=11)

int box_calls (int n)
{
  int * box;
  int * box.1_1;
  int _2;
  int _3;
  int _9;

  <bb 2> [local count: 1073741824]:
  set_box (&box, n_5(D));
  box.1_1 = box;
  _2 = ext_size (box.1_1);
  _3 = ext_size (box.1_1);
  _9 = _2 + _3;
  box ={v} {CLOBBER(eos)};
  return _9;

}


