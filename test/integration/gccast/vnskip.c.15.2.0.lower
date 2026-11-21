
;; Function same_ssa (same_ssa, funcdef_no=0, decl_uid=4475, cgraph_uid=1, symbol_order=0)

void same_ssa (struct A * a, struct B * b)
{
  _1 = b->next;
  a->pts = _1;
  _2 = b->next;
  _3 = _2 + 3;
  b->next = _3;
  return;
}



;; Function same_const (same_const, funcdef_no=1, decl_uid=4479, cgraph_uid=2, symbol_order=1)

int same_const (int * a, int * b)
{
  int D.4513;

  *a = 0;
  *b = 0;
  D.4513 = *a;
  goto <D.4514>;
  <D.4514>:
  return D.4513;
}



;; Function same_const3 (same_const3, funcdef_no=2, decl_uid=4484, cgraph_uid=3, symbol_order=2)

int same_const3 (int * a, int * b, int * c)
{
  int D.4515;

  *a = 0;
  *b = 0;
  *c = 0;
  D.4515 = *a;
  goto <D.4516>;
  <D.4516>:
  return D.4515;
}



;; Function other_const (other_const, funcdef_no=3, decl_uid=4488, cgraph_uid=4, symbol_order=3)

int other_const (int * a, int * b)
{
  int D.4517;

  *a = 1;
  *b = 0;
  D.4517 = *a;
  goto <D.4518>;
  <D.4518>:
  return D.4517;
}



;; Function set_gp (set_gp, funcdef_no=4, decl_uid=4494, cgraph_uid=8, symbol_order=7)

void set_gp (int n)
{
  _1 = mk ();
  gp = _1;
  _2 = mk ();
  pg = _2;
  use (n);
  return;
}



;; Function addr_ap (addr_ap, funcdef_no=5, decl_uid=4497, cgraph_uid=9, symbol_order=8)

int * * addr_ap ()
{
  int * * D.4519;

  D.4519 = &ap;
  goto <D.4520>;
  <D.4520>:
  return D.4519;
}



;; Function static_ptr (static_ptr, funcdef_no=6, decl_uid=4500, cgraph_uid=10, symbol_order=9)

int static_ptr ()
{
  int D.4521;

  gp.0_1 = gp;
  *gp.0_1 = 1;
  gp.1_2 = gp;
  D.4521 = MEM[(int *)gp.1_2 + 4B];
  goto <D.4522>;
  <D.4522>:
  return D.4521;
}



;; Function public_ptr (public_ptr, funcdef_no=7, decl_uid=4503, cgraph_uid=11, symbol_order=10)

int public_ptr ()
{
  int D.4523;

  pg.2_1 = pg;
  *pg.2_1 = 1;
  pg.3_2 = pg;
  D.4523 = MEM[(int *)pg.3_2 + 4B];
  goto <D.4524>;
  <D.4524>:
  return D.4523;
}



;; Function addressed_ptr (addressed_ptr, funcdef_no=8, decl_uid=4506, cgraph_uid=12, symbol_order=11)

int addressed_ptr ()
{
  int D.4525;

  ap.4_1 = ap;
  *ap.4_1 = 1;
  ap.5_2 = ap;
  D.4525 = MEM[(int *)ap.5_2 + 4B];
  goto <D.4526>;
  <D.4526>:
  return D.4525;
}



;; Function alloc_chk (alloc_chk, funcdef_no=9, decl_uid=4509, cgraph_uid=13, symbol_order=12)

void * alloc_chk (int n)
{
  void * p;
  void * D.4529;

  p = mk ();
  if (p == 0B) goto <D.4527>; else goto <D.4528>;
  <D.4527>:
  err ();
  D.4529 = 0B;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4530>;
  <D.4528>:
  use (n);
  D.4529 = p;
  goto <D.4530>;
  <D.4530>:
  return D.4529;
}


