
;; Function bump (bump, funcdef_no=0, decl_uid=3610, cgraph_uid=1, symbol_order=1)

__attribute__((noinline))
void bump (int * p)
{
  _1 = *p;
  _2 = _1 + 1;
  *p = _2;
  return;
}



;; Function set_box (set_box, funcdef_no=1, decl_uid=3614, cgraph_uid=2, symbol_order=2)

__attribute__((noinline))
void set_box (int * * b, int n)
{
  _1 = (long unsigned int) n;
  _2 = _1 * 4;
  _3 = (int *) _2;
  *b = _3;
  return;
}



;; Function set_ext (set_ext, funcdef_no=2, decl_uid=3617, cgraph_uid=3, symbol_order=3)

__attribute__((noinline))
void set_ext (int * p)
{
  *p = 2;
  ext (0B);
  return;
}



;; Function set_glob (set_glob, funcdef_no=3, decl_uid=3620, cgraph_uid=4, symbol_order=4)

__attribute__((noinline))
void set_glob (int * p)
{
  *p = 2;
  g_flag = 1;
  return;
}



;; Function local_then_ext (local_then_ext, funcdef_no=4, decl_uid=3623, cgraph_uid=5, symbol_order=5)

int local_then_ext (int n)
{
  int v;
  int D.3652;

  v = n;
  bump (&v);
  ext (&v);
  D.3652 = v;
  goto <D.3654>;
  <D.3654>:
  v = {CLOBBER(eol)};
  goto <D.3653>;
  <D.3653>:
  return D.3652;
}



;; Function local_then_ext_flags (local_then_ext_flags, funcdef_no=5, decl_uid=3628, cgraph_uid=6, symbol_order=6)

int local_then_ext_flags (int n, int * q)
{
  int v;
  int D.3655;

  v = n;
  bump (&v);
  ext (&v);
  _1 = *q;
  v.0_2 = v;
  D.3655 = _1 + v.0_2;
  goto <D.3657>;
  <D.3657>:
  v = {CLOBBER(eol)};
  goto <D.3656>;
  <D.3656>:
  return D.3655;
}



;; Function ext_then_local (ext_then_local, funcdef_no=6, decl_uid=3632, cgraph_uid=7, symbol_order=7)

int ext_then_local (int n)
{
  int v;
  int D.3658;

  v = n;
  ext (&v);
  bump (&v);
  D.3658 = v;
  goto <D.3660>;
  <D.3660>:
  v = {CLOBBER(eol)};
  goto <D.3659>;
  <D.3659>:
  return D.3658;
}



;; Function ext_only (ext_only, funcdef_no=7, decl_uid=3636, cgraph_uid=8, symbol_order=8)

int ext_only (int n)
{
  int v;
  int D.3661;

  v = n;
  ext (&v);
  ext (0B);
  D.3661 = v;
  goto <D.3663>;
  <D.3663>:
  v = {CLOBBER(eol)};
  goto <D.3662>;
  <D.3662>:
  return D.3661;
}



;; Function collapsed_callee (collapsed_callee, funcdef_no=8, decl_uid=3640, cgraph_uid=9, symbol_order=9)

int collapsed_callee (int n)
{
  int v;
  int D.3664;

  set_ext (&v);
  D.3664 = n;
  goto <D.3666>;
  <D.3666>:
  v = {CLOBBER(eol)};
  goto <D.3665>;
  <D.3665>:
  return D.3664;
}



;; Function global_callee (global_callee, funcdef_no=9, decl_uid=3644, cgraph_uid=10, symbol_order=10)

int global_callee (int n)
{
  int v;
  int D.3667;

  set_glob (&v);
  D.3667 = n;
  goto <D.3669>;
  <D.3669>:
  v = {CLOBBER(eol)};
  goto <D.3668>;
  <D.3668>:
  return D.3667;
}



;; Function box_calls (box_calls, funcdef_no=10, decl_uid=3648, cgraph_uid=11, symbol_order=11)

int box_calls (int n)
{
  int * box;
  int D.3670;

  set_box (&box, n);
  box.1_1 = box;
  _2 = ext_size (box.1_1);
  box.2_3 = box;
  _4 = ext_size (box.2_3);
  D.3670 = _2 + _4;
  goto <D.3672>;
  <D.3672>:
  box = {CLOBBER(eol)};
  goto <D.3671>;
  <D.3671>:
  return D.3670;
}


