
;; Function helper (helper, funcdef_no=0, decl_uid=4462, cgraph_uid=1, symbol_order=0)

int helper (char * q)
{
  int D.4479;

  q.0_1 = q;
  q = q.0_1 + 1;
  _2 = *q.0_1;
  _3 = (int) _2;
  D.4479 = _3 + 3;
  goto <D.4480>;
  <D.4480>:
  return D.4479;
}



;; Function kept (kept, funcdef_no=1, decl_uid=4465, cgraph_uid=2, symbol_order=1)

__attribute__((used))
int kept (char * q)
{
  int r;
  int D.4481;

  r = helper (q);
  q.1_1 = q;
  q = q.1_1 + 1;
  _2 = *q.1_1;
  _3 = (int) _2;
  D.4481 = r + _3;
  goto <D.4482>;
  <D.4482>:
  return D.4481;
}



;; Function dropped (dropped, funcdef_no=2, decl_uid=4469, cgraph_uid=3, symbol_order=2)

int dropped (char * q)
{
  int D.4483;

  q.2_1 = q;
  q = q.2_1 + 1;
  _2 = *q.2_1;
  _3 = (int) _2;
  D.4483 = _3 + -1;
  goto <D.4484>;
  <D.4484>:
  return D.4483;
}



;; Function pub (pub, funcdef_no=3, decl_uid=4472, cgraph_uid=4, symbol_order=3)

__attribute__((noinline))
int pub (char * q)
{
  int D.4485;

  q.3_1 = q;
  q = q.3_1 + 1;
  _2 = *q.3_1;
  _3 = (int) _2;
  D.4485 = _3 + 2;
  goto <D.4486>;
  <D.4486>:
  return D.4485;
}



;; Function both (both, funcdef_no=4, decl_uid=4475, cgraph_uid=5, symbol_order=4)

__attribute__((noinline, used))
int both (char * q)
{
  int t;
  int D.4487;

  t = pub (q);
  q.4_1 = q;
  q = q.4_1 + 1;
  _2 = *q.4_1;
  _3 = (int) _2;
  D.4487 = t * _3;
  goto <D.4488>;
  <D.4488>:
  return D.4487;
}


