
;; Function same_ssa (same_ssa, funcdef_no=0, decl_uid=3618, cgraph_uid=1, symbol_order=0)

void same_ssa (struct A * a, struct B * b)
{
  long long int _1;
  long long int _2;

  <bb 2> [local count: 1073741824]:
  _1 = b_4(D)->next;
  a_5(D)->pts = _1;
  _2 = _1 + 3;
  b_4(D)->next = _2;
  return;

}



;; Function same_const (same_const, funcdef_no=1, decl_uid=3622, cgraph_uid=2, symbol_order=1)

int same_const (int * a, int * b)
{
  <bb 2> [local count: 1073741824]:
  *a_2(D) = 0;
  *b_4(D) = 0;
  return 0;

}



;; Function same_const3 (same_const3, funcdef_no=2, decl_uid=3627, cgraph_uid=3, symbol_order=2)

int same_const3 (int * a, int * b, int * c)
{
  <bb 2> [local count: 1073741824]:
  *a_2(D) = 0;
  *b_4(D) = 0;
  *c_6(D) = 0;
  return 0;

}



;; Function other_const (other_const, funcdef_no=3, decl_uid=3631, cgraph_uid=4, symbol_order=3)

int other_const (int * a, int * b)
{
  int _6;

  <bb 2> [local count: 1073741824]:
  *a_2(D) = 1;
  *b_4(D) = 0;
  _6 = *a_2(D);
  return _6;

}



;; Function set_gp (set_gp, funcdef_no=4, decl_uid=3637, cgraph_uid=5, symbol_order=7)

void set_gp (int n)
{
  void * _1;
  void * _2;

  <bb 2> [local count: 1073741824]:
  _1 = mk ();
  gp = _1;
  _2 = mk ();
  pg = _2;
  use (n_8(D));
  return;

}



;; Function addr_ap (addr_ap, funcdef_no=5, decl_uid=3640, cgraph_uid=6, symbol_order=8)

int * * addr_ap ()
{
  <bb 2> [local count: 1073741824]:
  return &ap;

}



;; Function static_ptr (static_ptr, funcdef_no=6, decl_uid=3643, cgraph_uid=7, symbol_order=9)

int static_ptr ()
{
  int * gp.0_1;
  int _4;

  <bb 2> [local count: 1073741824]:
  gp.0_1 = gp;
  *gp.0_1 = 1;
  _4 = MEM[(int *)gp.0_1 + 4B];
  return _4;

}



;; Function public_ptr (public_ptr, funcdef_no=7, decl_uid=3646, cgraph_uid=8, symbol_order=10)

int public_ptr ()
{
  int * pg.2_1;
  int * pg.3_2;
  int _5;

  <bb 2> [local count: 1073741824]:
  pg.2_1 = pg;
  *pg.2_1 = 1;
  pg.3_2 = pg;
  _5 = MEM[(int *)pg.3_2 + 4B];
  return _5;

}



;; Function addressed_ptr (addressed_ptr, funcdef_no=8, decl_uid=3649, cgraph_uid=9, symbol_order=11)

int addressed_ptr ()
{
  int * ap.4_1;
  int * ap.5_2;
  int _5;

  <bb 2> [local count: 1073741824]:
  ap.4_1 = ap;
  *ap.4_1 = 1;
  ap.5_2 = ap;
  _5 = MEM[(int *)ap.5_2 + 4B];
  return _5;

}



;; Function alloc_chk (alloc_chk, funcdef_no=9, decl_uid=3652, cgraph_uid=10, symbol_order=12)

void * alloc_chk (int n)
{
  void * p;
  void * _1;

  <bb 2> [local count: 1073741824]:
  p_5 = mk ();
  if (p_5 == 0B)
    goto <bb 3>; [8.27%]
  else
    goto <bb 4>; [91.73%]

  <bb 3> [local count: 88798448]:
  err ();
  goto <bb 5>; [100.00%]

  <bb 4> [local count: 984943377]:
  use (n_6(D));

  <bb 5> [local count: 1073741824]:
  # _1 = PHI <0B(3), p_5(4)>
  return _1;

}


