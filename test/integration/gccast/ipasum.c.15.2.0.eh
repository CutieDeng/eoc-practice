
;; Function bump (bump, funcdef_no=0, decl_uid=4467, cgraph_uid=2, symbol_order=1)

__attribute__((noinline))
void bump (int * p)
{
  _1 = *p;
  _2 = _1 + 1;
  *p = _2;
  return;
}



;; Function set_box (set_box, funcdef_no=1, decl_uid=4471, cgraph_uid=3, symbol_order=2)

__attribute__((noinline))
void set_box (int * * b, int n)
{
  _1 = (long unsigned int) n;
  _2 = _1 * 4;
  _3 = (int *) _2;
  *b = _3;
  return;
}



;; Function set_ext (set_ext, funcdef_no=2, decl_uid=4474, cgraph_uid=4, symbol_order=3)

__attribute__((noinline))
void set_ext (int * p)
{
  *p = 2;
  ext (0B);
  return;
}



;; Function set_glob (set_glob, funcdef_no=3, decl_uid=4477, cgraph_uid=5, symbol_order=4)

__attribute__((noinline))
void set_glob (int * p)
{
  *p = 2;
  g_flag = 1;
  return;
}



;; Function local_then_ext (local_then_ext, funcdef_no=4, decl_uid=4480, cgraph_uid=6, symbol_order=5)

int local_then_ext (int n)
{
  int v;
  int D.4509;

  v = n;
  bump (&v);
  ext (&v);
  D.4509 = v;
  goto <D.4511>;
  <D.4511>:
  v = {CLOBBER(eos)};
  goto <D.4510>;
  <D.4510>:
  return D.4509;
}



;; Function local_then_ext_flags (local_then_ext_flags, funcdef_no=5, decl_uid=4485, cgraph_uid=7, symbol_order=6)

int local_then_ext_flags (int n, int * q)
{
  int v;
  int D.4512;

  v = n;
  bump (&v);
  ext (&v);
  _1 = *q;
  v.0_2 = v;
  D.4512 = _1 + v.0_2;
  goto <D.4514>;
  <D.4514>:
  v = {CLOBBER(eos)};
  goto <D.4513>;
  <D.4513>:
  return D.4512;
}



;; Function ext_then_local (ext_then_local, funcdef_no=6, decl_uid=4489, cgraph_uid=8, symbol_order=7)

int ext_then_local (int n)
{
  int v;
  int D.4515;

  v = n;
  ext (&v);
  bump (&v);
  D.4515 = v;
  goto <D.4517>;
  <D.4517>:
  v = {CLOBBER(eos)};
  goto <D.4516>;
  <D.4516>:
  return D.4515;
}



;; Function ext_only (ext_only, funcdef_no=7, decl_uid=4493, cgraph_uid=9, symbol_order=8)

int ext_only (int n)
{
  int v;
  int D.4518;

  v = n;
  ext (&v);
  ext (0B);
  D.4518 = v;
  goto <D.4520>;
  <D.4520>:
  v = {CLOBBER(eos)};
  goto <D.4519>;
  <D.4519>:
  return D.4518;
}



;; Function collapsed_callee (collapsed_callee, funcdef_no=8, decl_uid=4497, cgraph_uid=10, symbol_order=9)

int collapsed_callee (int n)
{
  int v;
  int D.4521;

  set_ext (&v);
  D.4521 = n;
  goto <D.4523>;
  <D.4523>:
  v = {CLOBBER(eos)};
  goto <D.4522>;
  <D.4522>:
  return D.4521;
}



;; Function global_callee (global_callee, funcdef_no=9, decl_uid=4501, cgraph_uid=11, symbol_order=10)

int global_callee (int n)
{
  int v;
  int D.4524;

  set_glob (&v);
  D.4524 = n;
  goto <D.4526>;
  <D.4526>:
  v = {CLOBBER(eos)};
  goto <D.4525>;
  <D.4525>:
  return D.4524;
}



;; Function box_calls (box_calls, funcdef_no=10, decl_uid=4505, cgraph_uid=12, symbol_order=11)

int box_calls (int n)
{
  int * box;
  int D.4527;

  set_box (&box, n);
  box.1_1 = box;
  _2 = ext_size (box.1_1);
  box.2_3 = box;
  _4 = ext_size (box.2_3);
  D.4527 = _2 + _4;
  goto <D.4529>;
  <D.4529>:
  box = {CLOBBER(eos)};
  goto <D.4528>;
  <D.4528>:
  return D.4527;
}


