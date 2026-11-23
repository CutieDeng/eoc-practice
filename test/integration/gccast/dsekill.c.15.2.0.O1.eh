
;; Function self_copy (self_copy, funcdef_no=6, decl_uid=4489, cgraph_uid=8, symbol_order=7)

int self_copy (int n, int * r)
{
  int v;
  int D.4523;

  v = n;
  set_then_add (&v, &v);
  ext (&v);
  _1 = *r;
  v.0_2 = v;
  D.4523 = _1 + v.0_2;
  goto <D.4525>;
  <D.4525>:
  v = {CLOBBER(eos)};
  goto <D.4524>;
  <D.4524>:
  return D.4523;
}



;; Function set_then_add (set_then_add, funcdef_no=5, decl_uid=4485, cgraph_uid=7, symbol_order=6)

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



;; Function killed_store (killed_store, funcdef_no=7, decl_uid=4493, cgraph_uid=9, symbol_order=8)

int killed_store (int n)
{
  int v;
  int D.4526;

  v = n;
  set_int (&v, 5);
  ext (&v);
  D.4526 = v;
  goto <D.4528>;
  <D.4528>:
  v = {CLOBBER(eos)};
  goto <D.4527>;
  <D.4527>:
  return D.4526;
}



;; Function set_int (set_int, funcdef_no=0, decl_uid=4467, cgraph_uid=1, symbol_order=0)

__attribute__((noinline))
void set_int (int * p, int x)
{
  *p = x;
  return;
}



;; Function read_first (read_first, funcdef_no=8, decl_uid=4498, cgraph_uid=10, symbol_order=9)

int read_first (int n, int * q)
{
  int v;
  int D.4529;

  v = n;
  bump (&v);
  ext (&v);
  _1 = *q;
  v.1_2 = v;
  D.4529 = _1 + v.1_2;
  goto <D.4531>;
  <D.4531>:
  v = {CLOBBER(eos)};
  goto <D.4530>;
  <D.4530>:
  return D.4529;
}



;; Function bump (bump, funcdef_no=1, decl_uid=4470, cgraph_uid=2, symbol_order=1)

__attribute__((noinline))
void bump (int * p)
{
  _1 = *p;
  _2 = _1 + 1;
  *p = _2;
  return;
}



;; Function cond_store (cond_store, funcdef_no=9, decl_uid=4503, cgraph_uid=11, symbol_order=10)

int cond_store (int n, int c)
{
  int v;
  int D.4532;

  v = n;
  maybe_set (&v, c);
  ext (&v);
  D.4532 = v;
  goto <D.4534>;
  <D.4534>:
  v = {CLOBBER(eos)};
  goto <D.4533>;
  <D.4533>:
  return D.4532;
}



;; Function maybe_set (maybe_set, funcdef_no=2, decl_uid=4474, cgraph_uid=3, symbol_order=2)

__attribute__((noinline))
void maybe_set (int * p, int c)
{
  if (c != 0) goto <D.4535>; else goto <D.4536>;
  <D.4535>:
  *p = 1;
  <D.4536>:
  return;
}



;; Function dead_call (dead_call, funcdef_no=10, decl_uid=4507, cgraph_uid=12, symbol_order=11)

int dead_call (int n)
{
  int v;
  int D.4537;

  set_int (&v, n);
  D.4537 = n + 1;
  goto <D.4539>;
  <D.4539>:
  v = {CLOBBER(eos)};
  goto <D.4538>;
  <D.4538>:
  return D.4537;
}



;; Function side_effect_call (side_effect_call, funcdef_no=11, decl_uid=4511, cgraph_uid=13, symbol_order=12)

int side_effect_call (int n)
{
  int v;
  int D.4540;

  set_ext (&v);
  D.4540 = n;
  goto <D.4542>;
  <D.4542>:
  v = {CLOBBER(eos)};
  goto <D.4541>;
  <D.4541>:
  return D.4540;
}



;; Function set_ext (set_ext, funcdef_no=3, decl_uid=4478, cgraph_uid=5, symbol_order=4)

__attribute__((noinline))
void set_ext (int * p)
{
  *p = 2;
  g_flag = 1;
  return;
}



;; Function used_result (used_result, funcdef_no=12, decl_uid=4515, cgraph_uid=14, symbol_order=13)

int used_result (int n)
{
  int v;
  int D.4543;

  _1 = set_ret (&v);
  D.4543 = n + _1;
  goto <D.4545>;
  <D.4545>:
  v = {CLOBBER(eos)};
  goto <D.4544>;
  <D.4544>:
  return D.4543;
}



;; Function set_ret (set_ret, funcdef_no=4, decl_uid=4481, cgraph_uid=6, symbol_order=5)

__attribute__((noinline))
int set_ret (int * p)
{
  int D.4546;

  *p = 3;
  D.4546 = 4;
  goto <D.4547>;
  <D.4547>:
  return D.4546;
}



;; Function unused_result (unused_result, funcdef_no=13, decl_uid=4519, cgraph_uid=15, symbol_order=14)

int unused_result (int n)
{
  int v;
  int D.4548;

  set_ret (&v);
  D.4548 = n;
  goto <D.4550>;
  <D.4550>:
  v = {CLOBBER(eos)};
  goto <D.4549>;
  <D.4549>:
  return D.4548;
}


