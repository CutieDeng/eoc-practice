
;; Function f (f, funcdef_no=0, decl_uid=3620, cgraph_uid=1, symbol_order=0)

int f ()
{
  char * p;
  int size;
  int _1;
  long unsigned int _2;
  int _3;
  int _13;

  <bb 2> [local count: 1073741824]:
  _1 = get ();
  size = _1;
  _2 = (long unsigned int) _1;
  p_9 = calloc (1, _2);
  if (p_9 == 0B)
    goto <bb 4>; [0.04%]
  else
    goto <bb 3>; [99.96%]

  <bb 3> [local count: 1073312329]:
  printf ("%d\n", _1);
  take (&size);
  use (p_9);
  _13 = size;

  <bb 4> [local count: 1073741824]:
  # _3 = PHI <-1(2), _13(3)>
  size ={v} {CLOBBER(eol)};
  return _3;

}



;; Function g (g, funcdef_no=1, decl_uid=3626, cgraph_uid=2, symbol_order=1)

int g (const char * src, long unsigned int n)
{
  char buf[8];
  int y;
  int x;
  int _1;

  <bb 2> [local count: 1073741824]:
  _1 = get ();
  x = _1;
  take (&x);
  y_6 = x;
  __builtin_memcpy (&buf, src_7(D), n_8(D));
  printf ("%d %d %s\n", y_6, y_6, &buf);
  x ={v} {CLOBBER(eol)};
  buf ={v} {CLOBBER(eol)};
  return 0;

}



;; Function h (h, funcdef_no=2, decl_uid=3632, cgraph_uid=3, symbol_order=2)

int h ()
{
  int r;
  void * p;

  <bb 2> [local count: 1073741824]:
  gi = 1;
  p_4 = malloc (4);
  r_5 = gi;
  use (p_4);
  return r_5;

}



;; Function k (k, funcdef_no=3, decl_uid=3637, cgraph_uid=4, symbol_order=3)

unsigned int k ()
{
  void * p;

  <bb 2> [local count: 1073741824]:
  gu = 1;
  p_4 = malloc (4);
  use (p_4);
  return 1;

}



;; Function m (m, funcdef_no=4, decl_uid=3642, cgraph_uid=5, symbol_order=4)

int m (int * q)
{
  int r;
  void * p;

  <bb 2> [local count: 1073741824]:
  *q_2(D) = 1;
  p_5 = malloc (4);
  r_6 = *q_2(D);
  use (p_5);
  return r_6;

}


