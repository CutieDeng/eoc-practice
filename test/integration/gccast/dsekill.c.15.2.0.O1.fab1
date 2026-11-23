
;; Function set_int (set_int, funcdef_no=0, decl_uid=4467, cgraph_uid=1, symbol_order=0)

__attribute__((noinline))
void set_int (int * p, int x)
{
  <bb 2> [local count: 1073741824]:
  *p_2(D) = x_3(D);
  return;

}



;; Function bump (bump, funcdef_no=1, decl_uid=4470, cgraph_uid=2, symbol_order=1)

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



;; Function maybe_set (maybe_set, funcdef_no=2, decl_uid=4474, cgraph_uid=3, symbol_order=2)

__attribute__((noinline))
void maybe_set (int * p, int c)
{
  <bb 2> [local count: 1073741824]:
  if (c_2(D) != 0)
    goto <bb 3>; [50.00%]
  else
    goto <bb 4>; [50.00%]

  <bb 3> [local count: 536870912]:
  *p_4(D) = 1;

  <bb 4> [local count: 1073741824]:
  return;

}



;; Function set_ext (set_ext, funcdef_no=3, decl_uid=4478, cgraph_uid=5, symbol_order=4)

__attribute__((noinline))
void set_ext (int * p)
{
  <bb 2> [local count: 1073741824]:
  *p_2(D) = 2;
  g_flag = 1;
  return;

}



;; Function set_ret (set_ret, funcdef_no=4, decl_uid=4481, cgraph_uid=6, symbol_order=5)

__attribute__((noinline))
int set_ret (int * p)
{
  <bb 2> [local count: 1073741824]:
  *p_2(D) = 3;
  return 4;

}



;; Function set_then_add (set_then_add, funcdef_no=5, decl_uid=4485, cgraph_uid=7, symbol_order=6)

__attribute__((noinline))
void set_then_add (int * p, int * q)
{
  int _1;
  int _2;

  <bb 2> [local count: 1073741824]:
  *p_4(D) = 1;
  _1 = *q_6(D);
  _2 = _1 + 1;
  *p_4(D) = _2;
  return;

}



;; Function self_copy (self_copy, funcdef_no=6, decl_uid=4489, cgraph_uid=8, symbol_order=7)

int self_copy (int n, int * r)
{
  int v;
  int _1;
  int v.0_2;
  int _9;

  <bb 2> [local count: 1073741824]:
  v = n_4(D);
  set_then_add (&v, &v);
  ext (&v);
  _1 = *r_8(D);
  v.0_2 = v;
  _9 = _1 + v.0_2;
  v ={v} {CLOBBER(eos)};
  return _9;

}



;; Function killed_store (killed_store, funcdef_no=7, decl_uid=4493, cgraph_uid=9, symbol_order=8)

int killed_store (int n)
{
  int v;
  int _5;

  <bb 2> [local count: 1073741824]:
  set_int (&v, 5);
  ext (&v);
  _5 = v;
  v ={v} {CLOBBER(eos)};
  return _5;

}



;; Function read_first (read_first, funcdef_no=8, decl_uid=4498, cgraph_uid=10, symbol_order=9)

int read_first (int n, int * q)
{
  int v;
  int _1;
  int v.1_2;
  int _9;

  <bb 2> [local count: 1073741824]:
  v = n_4(D);
  bump (&v);
  ext (&v);
  _1 = *q_8(D);
  v.1_2 = v;
  _9 = _1 + v.1_2;
  v ={v} {CLOBBER(eos)};
  return _9;

}



;; Function cond_store (cond_store, funcdef_no=9, decl_uid=4503, cgraph_uid=11, symbol_order=10)

int cond_store (int n, int c)
{
  int v;
  int _7;

  <bb 2> [local count: 1073741824]:
  v = n_2(D);
  maybe_set (&v, c_4(D));
  ext (&v);
  _7 = v;
  v ={v} {CLOBBER(eos)};
  return _7;

}



;; Function dead_call (dead_call, funcdef_no=10, decl_uid=4507, cgraph_uid=12, symbol_order=11)

int dead_call (int n)
{
  int _3;

  <bb 2> [local count: 1073741824]:
  _3 = n_2(D) + 1;
  return _3;

}



;; Function side_effect_call (side_effect_call, funcdef_no=11, decl_uid=4511, cgraph_uid=13, symbol_order=12)

int side_effect_call (int n)
{
  int v;

  <bb 2> [local count: 1073741824]:
  set_ext (&v);
  v ={v} {CLOBBER(eos)};
  return n_3(D);

}



;; Function used_result (used_result, funcdef_no=12, decl_uid=4515, cgraph_uid=14, symbol_order=13)

int used_result (int n)
{
  int v;
  int _1;
  int _5;

  <bb 2> [local count: 1073741824]:
  _1 = set_ret (&v);
  _5 = _1 + n_4(D);
  v ={v} {CLOBBER(eos)};
  return _5;

}



;; Function unused_result (unused_result, funcdef_no=13, decl_uid=4519, cgraph_uid=15, symbol_order=14)

int unused_result (int n)
{
  <bb 2> [local count: 1073741824]:
  return n_2(D);

}


