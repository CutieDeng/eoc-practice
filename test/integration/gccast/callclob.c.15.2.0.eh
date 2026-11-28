
;; Function f (f, funcdef_no=0, decl_uid=4477, cgraph_uid=1, symbol_order=0)

int f ()
{
  char * p;
  int size;
  int D.4506;

  _1 = get ();
  size = _1;
  size.0_2 = size;
  _3 = (long unsigned int) size.0_2;
  p = calloc (1, _3);
  if (p == 0B) goto <D.4504>; else goto <D.4505>;
  <D.4504>:
  D.4506 = -1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4508>;
  <D.4505>:
  size.1_4 = size;
  printf ("%d\n", size.1_4);
  take (&size);
  use (p);
  D.4506 = size;
  goto <D.4508>;
  <D.4508>:
  size = {CLOBBER(eos)};
  goto <D.4507>;
  <D.4507>:
  return D.4506;
}



;; Function g (g, funcdef_no=1, decl_uid=4483, cgraph_uid=2, symbol_order=1)

int g (const char * src, long unsigned int n)
{
  char buf[8];
  int y;
  int x;
  int D.4509;

  _1 = get ();
  x = _1;
  take (&x);
  y = x;
  __builtin_memcpy (&buf, src, n);
  x.2_2 = x;
  printf ("%d %d %s\n", y, x.2_2, &buf);
  D.4509 = 0;
  goto <D.4511>;
  <D.4511>:
  x = {CLOBBER(eos)};
  buf = {CLOBBER(eos)};
  goto <D.4510>;
  <D.4510>:
  return D.4509;
}



;; Function h (h, funcdef_no=2, decl_uid=4489, cgraph_uid=3, symbol_order=2)

int h ()
{
  int r;
  void * p;
  int D.4512;

  gi = 1;
  p = malloc (4);
  r = gi;
  use (p);
  D.4512 = r;
  goto <D.4513>;
  <D.4513>:
  return D.4512;
}



;; Function k (k, funcdef_no=3, decl_uid=4494, cgraph_uid=4, symbol_order=3)

unsigned int k ()
{
  unsigned int r;
  void * p;
  unsigned int D.4514;

  gu = 1;
  p = malloc (4);
  r = gu;
  use (p);
  D.4514 = r;
  goto <D.4515>;
  <D.4515>:
  return D.4514;
}



;; Function m (m, funcdef_no=4, decl_uid=4499, cgraph_uid=5, symbol_order=4)

int m (int * q)
{
  int r;
  void * p;
  int D.4516;

  *q = 1;
  p = malloc (4);
  r = *q;
  use (p);
  D.4516 = r;
  goto <D.4517>;
  <D.4517>:
  return D.4516;
}


