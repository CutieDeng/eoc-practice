
;; Function reuse (reuse, funcdef_no=0, decl_uid=3619, cgraph_uid=1, symbol_order=0)

int reuse (int v)
{
  struct pk * p;
  struct pk * _1;

  <bb 2> [local count: 1073741824]:
  _1 = pk_alloc ();
  p = _1;
  _1->idx = v_5(D);
  pk_use (_1, v_5(D));
  pk_free (&p);
  p ={v} {CLOBBER(eol)};
  return 0;

}



;; Function reuse_mapped (reuse_mapped, funcdef_no=1, decl_uid=3624, cgraph_uid=2, symbol_order=1)

int reuse_mapped (int * map, int n)
{
  int k;
  struct pk * p;
  struct pk * _1;
  long unsigned int _2;
  long unsigned int _3;
  int * _4;
  int _5;
  int _6;

  <bb 2> [local count: 1073741824]:
  _1 = pk_alloc ();
  p = _1;
  k_11 = _1->idx;
  if (k_11 >= n_12(D))
    goto <bb 4>; [0.52%]
  else
    goto <bb 3>; [99.48%]

  <bb 3> [local count: 1068158369]:
  _2 = (long unsigned int) k_11;
  _3 = _2 * 4;
  _4 = map_13(D) + _3;
  _5 = *_4;
  if (_5 < 0)
    goto <bb 4>; [1.46%]
  else
    goto <bb 5>; [98.54%]

  <bb 4> [local count: 21178570]:
  pk_free (&p);
  goto <bb 6>; [100.00%]

  <bb 5> [local count: 1052563255]:
  _1->idx = _5;
  pk_use (_1, _5);
  pk_free (&p);

  <bb 6> [local count: 1073741824]:
  # _6 = PHI <-1(4), 0(5)>
  p ={v} {CLOBBER(eol)};
  return _6;

}


