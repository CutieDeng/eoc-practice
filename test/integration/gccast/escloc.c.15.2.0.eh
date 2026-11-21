
;; Function init_box (init_box, funcdef_no=0, decl_uid=4470, cgraph_uid=1, symbol_order=0)

__attribute__((noinline))
void init_box (int * * box, int n)
{
  _1 = (long unsigned int) n;
  _2 = _1 * 4;
  _3 = (int *) _2;
  *box = _3;
  return;
}



;; Function no_escape (no_escape, funcdef_no=1, decl_uid=4473, cgraph_uid=2, symbol_order=1)

int no_escape (int n)
{
  int * p;
  int * box;
  int D.4505;

  init_box (&box, 3);
  p = box;
  ext_size (0B);
  box.0_1 = box;
  _2 = p == box.0_1;
  _3 = (int) _2;
  _4 = n + _3;
  box.1_5 = box;
  _6 = ext_size (box.1_5);
  D.4505 = _4 + _6;
  goto <D.4507>;
  <D.4507>:
  box = {CLOBBER(eos)};
  goto <D.4506>;
  <D.4506>:
  return D.4505;
}



;; Function ext_escape (ext_escape, funcdef_no=2, decl_uid=4478, cgraph_uid=3, symbol_order=2)

int ext_escape (int n)
{
  int a;
  int v;
  int D.4508;

  v = n;
  ext (&v);
  a = v;
  ext (0B);
  v.2_1 = v;
  D.4508 = a + v.2_1;
  goto <D.4510>;
  <D.4510>:
  v = {CLOBBER(eos)};
  goto <D.4509>;
  <D.4509>:
  return D.4508;
}



;; Function global_escape (global_escape, funcdef_no=3, decl_uid=4483, cgraph_uid=4, symbol_order=3)

int global_escape (int n)
{
  int a;
  int v;
  int D.4511;

  v = n;
  g_ptr = &v;
  a = v;
  ext (0B);
  v.3_1 = v;
  D.4511 = a + v.3_1;
  goto <D.4513>;
  <D.4513>:
  v = {CLOBBER(eos)};
  goto <D.4512>;
  <D.4512>:
  return D.4511;
}



;; Function indirect_escape (indirect_escape, funcdef_no=4, decl_uid=4488, cgraph_uid=5, symbol_order=4)

int indirect_escape (int n)
{
  int a;
  int * slot[1];
  int v;
  int D.4514;

  v = n;
  slot[0] = &v;
  ext (&slot);
  a = v;
  ext (0B);
  v.4_1 = v;
  D.4514 = a + v.4_1;
  goto <D.4516>;
  <D.4516>:
  v = {CLOBBER(eos)};
  slot = {CLOBBER(eos)};
  goto <D.4515>;
  <D.4515>:
  return D.4514;
}



;; Function param_escape (param_escape, funcdef_no=5, decl_uid=4495, cgraph_uid=6, symbol_order=5)

int param_escape (int * * out, int n)
{
  int a;
  int v;
  int D.4517;

  v = n;
  *out = &v;
  a = v;
  ext (0B);
  v.5_1 = v;
  D.4517 = a + v.5_1;
  goto <D.4519>;
  <D.4519>:
  v = {CLOBBER(eos)};
  goto <D.4518>;
  <D.4518>:
  return D.4517;
}



;; Function direct_only (direct_only, funcdef_no=6, decl_uid=4500, cgraph_uid=7, symbol_order=6)

int direct_only (int n)
{
  int a;
  int v;
  int D.4520;

  init_box (&v, 1);
  a = v;
  ext (0B);
  v.6_1 = v;
  D.4520 = a + v.6_1;
  goto <D.4522>;
  <D.4522>:
  v = {CLOBBER(eos)};
  goto <D.4521>;
  <D.4521>:
  return D.4520;
}


