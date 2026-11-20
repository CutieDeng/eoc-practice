
;; Function best (best, funcdef_no=3, decl_uid=5485, cgraph_uid=4, symbol_order=3)

int best (const int * p)
{
  int b;
  int D.5525;

  b = 0;
  if (p == 0B) goto <D.5523>; else goto <D.5524>;
  <D.5523>:
  D.5525 = 44100;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.5529>;
  <D.5524>:
  goto <D.5489>;
  <D.5490>:
  if (b == 0) goto <D.5526>; else goto <D.5528>;
  <D.5528>:
  _1 = *p;
  _2 = 44100 - _1;
  _3 = ABS_EXPR <_2>;
  _4 = 44100 - b;
  _5 = ABS_EXPR <_4>;
  if (_3 < _5) goto <D.5526>; else goto <D.5527>;
  <D.5526>:
  b = *p;
  <D.5527>:
  p = p + 4;
  <D.5489>:
  _6 = *p;
  if (_6 != 0) goto <D.5490>; else goto <D.5488>;
  <D.5488>:
  D.5525 = b;
  goto <D.5529>;
  <D.5529>:
  return D.5525;
}



;; Function first_flag (first_flag, funcdef_no=4, decl_uid=5492, cgraph_uid=5, symbol_order=4)

void first_flag (int n)
{
  int i;
  int first;

  first = 1;
  i = 0;
  goto <D.5499>;
  <D.5498>:
  if (first != 0) goto <D.5530>; else goto <D.5531>;
  <D.5530>:
  init ();
  <D.5531>:
  first = 0;
  body (i);
  i = i + 1;
  <D.5499>:
  if (i < n) goto <D.5498>; else goto <D.5496>;
  <D.5496>:
  return;
}



;; Function drain (drain, funcdef_no=5, decl_uid=5501, cgraph_uid=6, symbol_order=5)

int drain (int * s)
{
  int ret;
  int D.5536;

  ret = 0;
  goto <D.5505>;
  <D.5506>:
  ret = recv (s);
  if (ret == -35) goto <D.5504>; else goto <D.5532>;
  <D.5532>:
  if (ret == -541478725) goto <D.5504>; else goto <D.5533>;
  <D.5533>:
  if (ret < 0) goto <D.5534>; else goto <D.5535>;
  <D.5534>:
  D.5536 = ret;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.5537>;
  <D.5535>:
  emit (ret);
  <D.5505>:
  if (ret >= 0) goto <D.5506>; else goto <D.5504>;
  <D.5504>:
  _1 = ret == -541478725;
  D.5536 = (int) _1;
  goto <D.5537>;
  <D.5537>:
  return D.5536;
}



;; Function nested (nested, funcdef_no=6, decl_uid=5509, cgraph_uid=7, symbol_order=6)

int nested (const int * * rows, int n)
{
  int b;
  const int * p;
  int i;
  int t;
  int D.5541;

  t = 0;
  i = 0;
  goto <D.5521>;
  <D.5520>:
  _1 = (long unsigned int) i;
  _2 = _1 * 8;
  _3 = rows + _2;
  p = *_3;
  b = 0;
  goto <D.5518>;
  <D.5519>:
  if (b == 0) goto <D.5538>; else goto <D.5540>;
  <D.5540>:
  _4 = *p;
  if (b > _4) goto <D.5538>; else goto <D.5539>;
  <D.5538>:
  b = *p;
  <D.5539>:
  p = p + 4;
  <D.5518>:
  _5 = *p;
  if (_5 != 0) goto <D.5519>; else goto <D.5517>;
  <D.5517>:
  t = t + b;
  i = i + 1;
  <D.5521>:
  if (i < n) goto <D.5520>; else goto <D.5515>;
  <D.5515>:
  D.5541 = t;
  goto <D.5542>;
  <D.5542>:
  return D.5541;
}


