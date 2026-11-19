
;; Function c_pad (c_pad, funcdef_no=0, decl_uid=4467, cgraph_uid=1, symbol_order=0)

void c_pad ()
{
  struct P p;

  p = {};
  p.c = 1;
  p.i = 2;
  use (&p);
  p = {CLOBBER(eos)};
  return;
}



;; Function c_zeros (c_zeros, funcdef_no=1, decl_uid=4471, cgraph_uid=2, symbol_order=1)

void c_zeros ()
{
  int v[10];

  v = {};
  v[0] = 1;
  use (&v);
  v = {CLOBBER(eos)};
  return;
}


