
;; Function c_pad (c_pad, funcdef_no=0, decl_uid=4467, cgraph_uid=1, symbol_order=0)

void c_pad ()
{
  struct P p;

  <bb 2> [local count: 1073741824]:
  MEM <char[4]> [(struct P *)&p] = {};
  p.c = 1;
  p.i = 2;
  use (&p);
  p ={v} {CLOBBER(eos)};
  return;

}



;; Function c_zeros (c_zeros, funcdef_no=1, decl_uid=4471, cgraph_uid=2, symbol_order=1)

void c_zeros ()
{
  int v[10];

  <bb 2> [local count: 1073741824]:
  MEM <char[36]> [(int[10] *)&v + 4B] = {};
  v[0] = 1;
  use (&v);
  v ={v} {CLOBBER(eos)};
  return;

}


