
;; Function f (f, funcdef_no=0, decl_uid=3620, cgraph_uid=1, symbol_order=0)

int f ()
{
  char * p;
  int size;
  int D.3649;

  _1 = get ();
  size = _1;
  size.0_2 = size;
  _3 = (long unsigned int) size.0_2;
  p = calloc (1, _3);
  if (p == 0B) goto <D.3647>; else goto <D.3648>;
  <D.3647>:
  D.3649 = -1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3651>;
  <D.3648>:
  size.1_4 = size;
  printf ("%d\n", size.1_4);
  take (&size);
  use (p);
  D.3649 = size;
  goto <D.3651>;
  <D.3651>:
  size = {CLOBBER(eol)};
  goto <D.3650>;
  <D.3650>:
  return D.3649;
}



;; Function g (g, funcdef_no=1, decl_uid=3626, cgraph_uid=2, symbol_order=1)

int g (const char * src, long unsigned int n)
{
  char buf[8];
  int y;
  int x;
  int D.3652;

  _1 = get ();
  x = _1;
  take (&x);
  y = x;
  __builtin_memcpy (&buf, src, n);
  x.2_2 = x;
  printf ("%d %d %s\n", y, x.2_2, &buf);
  D.3652 = 0;
  goto <D.3654>;
  <D.3654>:
  x = {CLOBBER(eol)};
  buf = {CLOBBER(eol)};
  goto <D.3653>;
  <D.3653>:
  return D.3652;
}



;; Function h (h, funcdef_no=2, decl_uid=3632, cgraph_uid=3, symbol_order=2)

int h ()
{
  int r;
  void * p;
  int D.3655;

  gi = 1;
  p = malloc (4);
  r = gi;
  use (p);
  D.3655 = r;
  goto <D.3656>;
  <D.3656>:
  return D.3655;
}



;; Function k (k, funcdef_no=3, decl_uid=3637, cgraph_uid=4, symbol_order=3)

unsigned int k ()
{
  unsigned int r;
  void * p;
  unsigned int D.3657;

  gu = 1;
  p = malloc (4);
  r = gu;
  use (p);
  D.3657 = r;
  goto <D.3658>;
  <D.3658>:
  return D.3657;
}



;; Function m (m, funcdef_no=4, decl_uid=3642, cgraph_uid=5, symbol_order=4)

int m (int * q)
{
  int r;
  void * p;
  int D.3659;

  *q = 1;
  p = malloc (4);
  r = *q;
  use (p);
  D.3659 = r;
  goto <D.3660>;
  <D.3660>:
  return D.3659;
}


