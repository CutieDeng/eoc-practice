
;; Function reuse (reuse, funcdef_no=0, decl_uid=4476, cgraph_uid=1, symbol_order=0)

int reuse (int v)
{
  struct pk * p;
  int D.4486;

  _1 = pk_alloc ();
  p = _1;
  p.0_2 = p;
  p.0_2->idx = v;
  p.1_3 = p;
  p.2_4 = p;
  _5 = p.2_4->idx;
  pk_use (p.1_3, _5);
  pk_free (&p);
  D.4486 = 0;
  goto <D.4488>;
  <D.4488>:
  p = {CLOBBER(eos)};
  goto <D.4487>;
  <D.4487>:
  return D.4486;
}



;; Function reuse_mapped (reuse_mapped, funcdef_no=1, decl_uid=4481, cgraph_uid=2, symbol_order=1)

int reuse_mapped (int * map, int n)
{
  int k;
  struct pk * p;
  int D.4492;

  _1 = pk_alloc ();
  p = _1;
  p.3_2 = p;
  k = p.3_2->idx;
  if (k >= n) goto <D.4489>; else goto <D.4491>;
  <D.4491>:
  _3 = (long unsigned int) k;
  _4 = _3 * 4;
  _5 = map + _4;
  _6 = *_5;
  if (_6 < 0) goto <D.4489>; else goto <D.4490>;
  <D.4489>:
  pk_free (&p);
  D.4492 = -1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4494>;
  <D.4490>:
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
  D.4492 = 0;
  goto <D.4494>;
  <D.4494>:
  p = {CLOBBER(eos)};
  goto <D.4493>;
  <D.4493>:
  return D.4492;
}


