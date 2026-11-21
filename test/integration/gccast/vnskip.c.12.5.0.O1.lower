
;; Function same_ssa (same_ssa, funcdef_no=0, decl_uid=3618, cgraph_uid=1, symbol_order=0)

void same_ssa (struct A * a, struct B * b)
{
  _1 = b->next;
  a->pts = _1;
  _2 = b->next;
  _3 = _2 + 3;
  b->next = _3;
  return;
}



;; Function same_const (same_const, funcdef_no=1, decl_uid=3622, cgraph_uid=2, symbol_order=1)

int same_const (int * a, int * b)
{
  int D.3656;

  *a = 0;
  *b = 0;
  D.3656 = *a;
  goto <D.3657>;
  <D.3657>:
  return D.3656;
}



;; Function same_const3 (same_const3, funcdef_no=2, decl_uid=3627, cgraph_uid=3, symbol_order=2)

int same_const3 (int * a, int * b, int * c)
{
  int D.3658;

  *a = 0;
  *b = 0;
  *c = 0;
  D.3658 = *a;
  goto <D.3659>;
  <D.3659>:
  return D.3658;
}



;; Function other_const (other_const, funcdef_no=3, decl_uid=3631, cgraph_uid=4, symbol_order=3)

int other_const (int * a, int * b)
{
  int D.3660;

  *a = 1;
  *b = 0;
  D.3660 = *a;
  goto <D.3661>;
  <D.3661>:
  return D.3660;
}



;; Function set_gp (set_gp, funcdef_no=4, decl_uid=3637, cgraph_uid=5, symbol_order=7)

void set_gp (int n)
{
  _1 = mk ();
  gp = _1;
  _2 = mk ();
  pg = _2;
  use (n);
  return;
}



;; Function addr_ap (addr_ap, funcdef_no=5, decl_uid=3640, cgraph_uid=6, symbol_order=8)

int * * addr_ap ()
{
  int * * D.3662;

  D.3662 = &ap;
  goto <D.3663>;
  <D.3663>:
  return D.3662;
}



;; Function static_ptr (static_ptr, funcdef_no=6, decl_uid=3643, cgraph_uid=7, symbol_order=9)

int static_ptr ()
{
  int D.3664;

  gp.0_1 = gp;
  *gp.0_1 = 1;
  gp.1_2 = gp;
  D.3664 = MEM[(int *)gp.1_2 + 4B];
  goto <D.3665>;
  <D.3665>:
  return D.3664;
}



;; Function public_ptr (public_ptr, funcdef_no=7, decl_uid=3646, cgraph_uid=8, symbol_order=10)

int public_ptr ()
{
  int D.3666;

  pg.2_1 = pg;
  *pg.2_1 = 1;
  pg.3_2 = pg;
  D.3666 = MEM[(int *)pg.3_2 + 4B];
  goto <D.3667>;
  <D.3667>:
  return D.3666;
}



;; Function addressed_ptr (addressed_ptr, funcdef_no=8, decl_uid=3649, cgraph_uid=9, symbol_order=11)

int addressed_ptr ()
{
  int D.3668;

  ap.4_1 = ap;
  *ap.4_1 = 1;
  ap.5_2 = ap;
  D.3668 = MEM[(int *)ap.5_2 + 4B];
  goto <D.3669>;
  <D.3669>:
  return D.3668;
}



;; Function alloc_chk (alloc_chk, funcdef_no=9, decl_uid=3652, cgraph_uid=10, symbol_order=12)

void * alloc_chk (int n)
{
  void * p;
  void * D.3672;

  p = mk ();
  if (p == 0B) goto <D.3670>; else goto <D.3671>;
  <D.3670>:
  err ();
  D.3672 = 0B;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3673>;
  <D.3671>:
  use (n);
  D.3672 = p;
  goto <D.3673>;
  <D.3673>:
  return D.3672;
}


