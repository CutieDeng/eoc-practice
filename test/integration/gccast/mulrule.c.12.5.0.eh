
;; Function r1 (r1, funcdef_no=0, decl_uid=3607, cgraph_uid=1, symbol_order=0)

unsigned int r1 (unsigned int a, unsigned int b, unsigned int c)
{
  unsigned int u;
  unsigned int v;
  unsigned int t;
  unsigned int D.3649;

  t = -a;
  v = -b;
  u = t * v;
  D.3649 = u * c;
  goto <D.3650>;
  <D.3650>:
  return D.3649;
}



;; Function r2 (r2, funcdef_no=1, decl_uid=3614, cgraph_uid=2, symbol_order=1)

unsigned int r2 (unsigned int a, unsigned int b)
{
  unsigned int u;
  unsigned int t;
  unsigned int D.3651;

  t = -a;
  u = t * 5;
  D.3651 = u * b;
  goto <D.3652>;
  <D.3652>:
  return D.3651;
}



;; Function r3 (r3, funcdef_no=2, decl_uid=3621, cgraph_uid=3, symbol_order=2)

unsigned int r3 (unsigned int a, unsigned int b, unsigned int c)
{
  unsigned int w;
  unsigned int u;
  unsigned int t;
  unsigned int D.3653;

  t = -a;
  u = t * b;
  w = c * 7;
  D.3653 = u * w;
  goto <D.3654>;
  <D.3654>:
  return D.3653;
}



;; Function r4 (r4, funcdef_no=3, decl_uid=3628, cgraph_uid=4, symbol_order=3)

int r4 (int a, int b)
{
  int t;
  int D.3655;

  t = -a;
  D.3655 = t + b;
  goto <D.3656>;
  <D.3656>:
  return D.3655;
}



;; Function r5 (r5, funcdef_no=4, decl_uid=3634, cgraph_uid=5, symbol_order=4)

unsigned int r5 (unsigned int a, unsigned int b, unsigned int c)
{
  unsigned int d;
  unsigned int t;
  unsigned int D.3657;

  t = -a;
  d = b - c;
  D.3657 = t * d;
  goto <D.3658>;
  <D.3658>:
  return D.3657;
}



;; Function r6 (r6, funcdef_no=5, decl_uid=3640, cgraph_uid=6, symbol_order=5)

int r6 (int a, int b)
{
  int t;
  int D.3659;

  t = -a;
  _1 = t * 3;
  D.3659 = b + _1;
  goto <D.3660>;
  <D.3660>:
  return D.3659;
}



;; Function r7 (r7, funcdef_no=6, decl_uid=3645, cgraph_uid=7, symbol_order=6)

int r7 (int a, int b)
{
  int c;
  int D.3663;

  c = -1;
  if (b != 0) goto <D.3661>; else goto <D.3662>;
  <D.3661>:
  c = -1;
  <D.3662>:
  _1 = a * c;
  D.3663 = b + _1;
  goto <D.3664>;
  <D.3664>:
  return D.3663;
}


