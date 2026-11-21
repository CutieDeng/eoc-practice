
;; Function no_escape (no_escape, funcdef_no=1, decl_uid=3616, cgraph_uid=2, symbol_order=1)

int no_escape (int n)
{
  int * p;
  int * box;
  int D.3648;

  init_box (&box, 3);
  p = box;
  ext_size (0B);
  box.0_1 = box;
  _2 = p == box.0_1;
  _3 = (int) _2;
  _4 = n + _3;
  box.1_5 = box;
  _6 = ext_size (box.1_5);
  D.3648 = _4 + _6;
  goto <D.3650>;
  <D.3650>:
  box = {CLOBBER(eol)};
  goto <D.3649>;
  <D.3649>:
  return D.3648;
}



;; Function init_box (init_box, funcdef_no=0, decl_uid=3613, cgraph_uid=1, symbol_order=0)

__attribute__((noinline))
void init_box (int * * box, int n)
{
  _1 = (long unsigned int) n;
  _2 = _1 * 4;
  _3 = (int *) _2;
  *box = _3;
  return;
}



;; Function ext_escape (ext_escape, funcdef_no=2, decl_uid=3621, cgraph_uid=3, symbol_order=2)

int ext_escape (int n)
{
  int a;
  int v;
  int D.3651;

  v = n;
  ext (&v);
  a = v;
  ext (0B);
  v.2_1 = v;
  D.3651 = a + v.2_1;
  goto <D.3653>;
  <D.3653>:
  v = {CLOBBER(eol)};
  goto <D.3652>;
  <D.3652>:
  return D.3651;
}



;; Function global_escape (global_escape, funcdef_no=3, decl_uid=3626, cgraph_uid=4, symbol_order=3)

int global_escape (int n)
{
  int a;
  int v;
  int D.3654;

  v = n;
  g_ptr = &v;
  a = v;
  ext (0B);
  v.3_1 = v;
  D.3654 = a + v.3_1;
  goto <D.3656>;
  <D.3656>:
  v = {CLOBBER(eol)};
  goto <D.3655>;
  <D.3655>:
  return D.3654;
}



;; Function indirect_escape (indirect_escape, funcdef_no=4, decl_uid=3631, cgraph_uid=5, symbol_order=4)

int indirect_escape (int n)
{
  int a;
  int * slot[1];
  int v;
  int D.3657;

  v = n;
  slot[0] = &v;
  ext (&slot);
  a = v;
  ext (0B);
  v.4_1 = v;
  D.3657 = a + v.4_1;
  goto <D.3659>;
  <D.3659>:
  v = {CLOBBER(eol)};
  slot = {CLOBBER(eol)};
  goto <D.3658>;
  <D.3658>:
  return D.3657;
}



;; Function param_escape (param_escape, funcdef_no=5, decl_uid=3638, cgraph_uid=6, symbol_order=5)

int param_escape (int * * out, int n)
{
  int a;
  int v;
  int D.3660;

  v = n;
  *out = &v;
  a = v;
  ext (0B);
  v.5_1 = v;
  D.3660 = a + v.5_1;
  goto <D.3662>;
  <D.3662>:
  v = {CLOBBER(eol)};
  goto <D.3661>;
  <D.3661>:
  return D.3660;
}



;; Function direct_only (direct_only, funcdef_no=6, decl_uid=3643, cgraph_uid=7, symbol_order=6)

int direct_only (int n)
{
  int a;
  int v;
  int D.3663;

  init_box (&v, 1);
  a = v;
  ext (0B);
  v.6_1 = v;
  D.3663 = a + v.6_1;
  goto <D.3665>;
  <D.3665>:
  v = {CLOBBER(eol)};
  goto <D.3664>;
  <D.3664>:
  return D.3663;
}


