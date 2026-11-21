
;; Function init_box (init_box, funcdef_no=0, decl_uid=3613, cgraph_uid=1, symbol_order=0)

__attribute__((noinline))
void init_box (int * * box, int n)
{
  long unsigned int _1;
  long unsigned int _2;
  int * _3;

  <bb 2> [local count: 1073741824]:
  _1 = (long unsigned int) n_4(D);
  _2 = _1 * 4;
  _3 = (int *) _2;
  *box_6(D) = _3;
  return;

}



;; Function no_escape (no_escape, funcdef_no=1, decl_uid=3616, cgraph_uid=2, symbol_order=1)

int no_escape (int n)
{
  int * p;
  int * box;
  int _1;
  int _2;
  int _9;

  <bb 2> [local count: 1073741824]:
  init_box (&box, 3);
  p_5 = box;
  ext_size (0B);
  _1 = n_7(D) + 1;
  _2 = ext_size (p_5);
  _9 = _1 + _2;
  box ={v} {CLOBBER(eol)};
  return _9;

}



;; Function ext_escape (ext_escape, funcdef_no=2, decl_uid=3621, cgraph_uid=3, symbol_order=2)

int ext_escape (int n)
{
  int a;
  int v;
  int v.2_1;
  int _8;

  <bb 2> [local count: 1073741824]:
  v = n_3(D);
  ext (&v);
  a_6 = v;
  ext (0B);
  v.2_1 = v;
  _8 = v.2_1 + a_6;
  v ={v} {CLOBBER(eol)};
  return _8;

}



;; Function global_escape (global_escape, funcdef_no=3, decl_uid=3626, cgraph_uid=4, symbol_order=3)

int global_escape (int n)
{
  int v;
  int v.3_1;
  int _7;

  <bb 2> [local count: 1073741824]:
  v = n_3(D);
  g_ptr = &v;
  ext (0B);
  v.3_1 = v;
  _7 = v.3_1 + n_3(D);
  v ={v} {CLOBBER(eol)};
  return _7;

}



;; Function indirect_escape (indirect_escape, funcdef_no=4, decl_uid=3631, cgraph_uid=5, symbol_order=4)

int indirect_escape (int n)
{
  int a;
  int * slot[1];
  int v;
  int v.4_1;
  int _9;

  <bb 2> [local count: 1073741824]:
  v = n_3(D);
  slot[0] = &v;
  ext (&slot);
  a_7 = v;
  ext (0B);
  v.4_1 = v;
  _9 = v.4_1 + a_7;
  v ={v} {CLOBBER(eol)};
  slot ={v} {CLOBBER(eol)};
  return _9;

}



;; Function param_escape (param_escape, funcdef_no=5, decl_uid=3638, cgraph_uid=6, symbol_order=5)

int param_escape (int * * out, int n)
{
  int v;
  int v.5_1;
  int _8;

  <bb 2> [local count: 1073741824]:
  v = n_3(D);
  *out_5(D) = &v;
  ext (0B);
  v.5_1 = v;
  _8 = v.5_1 + n_3(D);
  v ={v} {CLOBBER(eol)};
  return _8;

}



;; Function direct_only (direct_only, funcdef_no=6, decl_uid=3643, cgraph_uid=7, symbol_order=6)

int direct_only (int n)
{
  int a;
  int v;
  int _5;

  <bb 2> [local count: 1073741824]:
  init_box (&v, 1);
  a_3 = v;
  ext (0B);
  _5 = a_3 * 2;
  v ={v} {CLOBBER(eol)};
  return _5;

}


