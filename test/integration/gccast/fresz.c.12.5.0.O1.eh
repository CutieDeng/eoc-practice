
;; Function reuse (reuse, funcdef_no=0, decl_uid=3619, cgraph_uid=1, symbol_order=0)

int reuse (int v)
{
  struct pk * p;
  int D.3629;

  _1 = pk_alloc ();
  p = _1;
  p.0_2 = p;
  p.0_2->idx = v;
  p.1_3 = p;
  p.2_4 = p;
  _5 = p.2_4->idx;
  pk_use (p.1_3, _5);
  pk_free (&p);
  D.3629 = 0;
  goto <D.3631>;
  <D.3631>:
  p = {CLOBBER(eol)};
  goto <D.3630>;
  <D.3630>:
  return D.3629;
}



;; Function reuse_mapped (reuse_mapped, funcdef_no=1, decl_uid=3624, cgraph_uid=2, symbol_order=1)

int reuse_mapped (int * map, int n)
{
  int k;
  struct pk * p;
  int D.3635;

  _1 = pk_alloc ();
  p = _1;
  p.3_2 = p;
  k = p.3_2->idx;
  if (k >= n) goto <D.3632>; else goto <D.3634>;
  <D.3634>:
  _3 = (long unsigned int) k;
  _4 = _3 * 4;
  _5 = map + _4;
  _6 = *_5;
  if (_6 < 0) goto <D.3632>; else goto <D.3633>;
  <D.3632>:
  pk_free (&p);
  D.3635 = -1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3637>;
  <D.3633>:
  _7 = (long unsigned int) k;
  _8 = _7 * 4;
  _9 = map + _8;
  p.4_10 = p;
  _11 = *_9;
  p.4_10->idx = _11;
  p.5_12 = p;
  p.6_13 = p;
  _14 = p.6_13->idx;
  pk_use (p.5_12, _14);
  pk_free (&p);
  D.3635 = 0;
  goto <D.3637>;
  <D.3637>:
  p = {CLOBBER(eol)};
  goto <D.3636>;
  <D.3636>:
  return D.3635;
}


