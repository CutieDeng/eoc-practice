
;; Function self_copy (self_copy, funcdef_no=6, decl_uid=3632, cgraph_uid=7, symbol_order=7)

int self_copy (int n, int * r)
{
  int v;
  int D.3666;

  v = n;
  set_then_add (&v, &v);
  ext (&v);
  _1 = *r;
  v.0_2 = v;
  D.3666 = _1 + v.0_2;
  goto <D.3668>;
  <D.3668>:
  v = {CLOBBER(eol)};
  goto <D.3667>;
  <D.3667>:
  return D.3666;
}



;; Function set_then_add (set_then_add, funcdef_no=5, decl_uid=3628, cgraph_uid=6, symbol_order=6)

__attribute__((noinline))
void set_then_add (int * p, int * q)
{
  *p = 1;
  _1 = *p;
  _2 = *q;
  _3 = _1 + _2;
  *p = _3;
  return;
}



;; Function killed_store (killed_store, funcdef_no=7, decl_uid=3636, cgraph_uid=8, symbol_order=8)

int killed_store (int n)
{
  int v;
  int D.3669;

  v = n;
  set_int (&v, 5);
  ext (&v);
  D.3669 = v;
  goto <D.3671>;
  <D.3671>:
  v = {CLOBBER(eol)};
  goto <D.3670>;
  <D.3670>:
  return D.3669;
}



;; Function set_int (set_int, funcdef_no=0, decl_uid=3610, cgraph_uid=1, symbol_order=0)

__attribute__((noinline))
void set_int (int * p, int x)
{
  *p = x;
  return;
}



;; Function read_first (read_first, funcdef_no=8, decl_uid=3641, cgraph_uid=9, symbol_order=9)

int read_first (int n, int * q)
{
  int v;
  int D.3672;

  v = n;
  bump (&v);
  ext (&v);
  _1 = *q;
  v.1_2 = v;
  D.3672 = _1 + v.1_2;
  goto <D.3674>;
  <D.3674>:
  v = {CLOBBER(eol)};
  goto <D.3673>;
  <D.3673>:
  return D.3672;
}



;; Function bump (bump, funcdef_no=1, decl_uid=3613, cgraph_uid=2, symbol_order=1)

__attribute__((noinline))
void bump (int * p)
{
  _1 = *p;
  _2 = _1 + 1;
  *p = _2;
  return;
}



;; Function cond_store (cond_store, funcdef_no=9, decl_uid=3646, cgraph_uid=10, symbol_order=10)

int cond_store (int n, int c)
{
  int v;
  int D.3675;

  v = n;
  maybe_set (&v, c);
  ext (&v);
  D.3675 = v;
  goto <D.3677>;
  <D.3677>:
  v = {CLOBBER(eol)};
  goto <D.3676>;
  <D.3676>:
  return D.3675;
}



;; Function maybe_set (maybe_set, funcdef_no=2, decl_uid=3617, cgraph_uid=3, symbol_order=2)

__attribute__((noinline))
void maybe_set (int * p, int c)
{
  if (c != 0) goto <D.3678>; else goto <D.3679>;
  <D.3678>:
  *p = 1;
  <D.3679>:
  return;
}



;; Function dead_call (dead_call, funcdef_no=10, decl_uid=3650, cgraph_uid=11, symbol_order=11)

int dead_call (int n)
{
  int v;
  int D.3680;

  set_int (&v, n);
  D.3680 = n + 1;
  goto <D.3682>;
  <D.3682>:
  v = {CLOBBER(eol)};
  goto <D.3681>;
  <D.3681>:
  return D.3680;
}



;; Function side_effect_call (side_effect_call, funcdef_no=11, decl_uid=3654, cgraph_uid=12, symbol_order=12)

int side_effect_call (int n)
{
  int v;
  int D.3683;

  set_ext (&v);
  D.3683 = n;
  goto <D.3685>;
  <D.3685>:
  v = {CLOBBER(eol)};
  goto <D.3684>;
  <D.3684>:
  return D.3683;
}



;; Function set_ext (set_ext, funcdef_no=3, decl_uid=3621, cgraph_uid=4, symbol_order=4)

__attribute__((noinline))
void set_ext (int * p)
{
  *p = 2;
  g_flag = 1;
  return;
}



;; Function used_result (used_result, funcdef_no=12, decl_uid=3658, cgraph_uid=13, symbol_order=13)

int used_result (int n)
{
  int v;
  int D.3686;

  _1 = set_ret (&v);
  D.3686 = n + _1;
  goto <D.3688>;
  <D.3688>:
  v = {CLOBBER(eol)};
  goto <D.3687>;
  <D.3687>:
  return D.3686;
}



;; Function set_ret (set_ret, funcdef_no=4, decl_uid=3624, cgraph_uid=5, symbol_order=5)

__attribute__((noinline))
int set_ret (int * p)
{
  int D.3689;

  *p = 3;
  D.3689 = 4;
  goto <D.3690>;
  <D.3690>:
  return D.3689;
}



;; Function unused_result (unused_result, funcdef_no=13, decl_uid=3662, cgraph_uid=14, symbol_order=14)

int unused_result (int n)
{
  int v;
  int D.3691;

  set_ret (&v);
  D.3691 = n;
  goto <D.3693>;
  <D.3693>:
  v = {CLOBBER(eol)};
  goto <D.3692>;
  <D.3692>:
  return D.3691;
}


