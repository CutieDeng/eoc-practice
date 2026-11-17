
;; Function helper (helper, funcdef_no=0, decl_uid=3605, cgraph_uid=1, symbol_order=0)

int helper (char * q)
{
  int D.3622;

  q.0_1 = q;
  q = q.0_1 + 1;
  _2 = *q.0_1;
  _3 = (int) _2;
  D.3622 = _3 + 3;
  goto <D.3623>;
  <D.3623>:
  return D.3622;
}



;; Function kept (kept, funcdef_no=1, decl_uid=3608, cgraph_uid=2, symbol_order=1)

__attribute__((used))
int kept (char * q)
{
  int r;
  int D.3624;

  r = helper (q);
  q.1_1 = q;
  q = q.1_1 + 1;
  _2 = *q.1_1;
  _3 = (int) _2;
  D.3624 = r + _3;
  goto <D.3625>;
  <D.3625>:
  return D.3624;
}



;; Function dropped (dropped, funcdef_no=2, decl_uid=3612, cgraph_uid=3, symbol_order=2)

int dropped (char * q)
{
  int D.3626;

  q.2_1 = q;
  q = q.2_1 + 1;
  _2 = *q.2_1;
  _3 = (int) _2;
  D.3626 = _3 + -1;
  goto <D.3627>;
  <D.3627>:
  return D.3626;
}



;; Function pub (pub, funcdef_no=3, decl_uid=3615, cgraph_uid=4, symbol_order=3)

__attribute__((noinline))
int pub (char * q)
{
  int D.3628;

  q.3_1 = q;
  q = q.3_1 + 1;
  _2 = *q.3_1;
  _3 = (int) _2;
  D.3628 = _3 + 2;
  goto <D.3629>;
  <D.3629>:
  return D.3628;
}



;; Function both (both, funcdef_no=4, decl_uid=3618, cgraph_uid=5, symbol_order=4)

__attribute__((noinline, used))
int both (char * q)
{
  int t;
  int D.3630;

  t = pub (q);
  q.4_1 = q;
  q = q.4_1 + 1;
  _2 = *q.4_1;
  _3 = (int) _2;
  D.3630 = t * _3;
  goto <D.3631>;
  <D.3631>:
  return D.3630;
}


