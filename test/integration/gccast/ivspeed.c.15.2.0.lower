
;; Function hot_loop (hot_loop, funcdef_no=3, decl_uid=5481, cgraph_uid=4, symbol_order=3)

int hot_loop (int n)
{
  int i;
  int s;
  int D.5506;
  int D.5505;

  s = 0;
  i = 0;
  goto <D.5488>;
  <D.5487>:
  D.5505 = get (i);
  s = D.5505 + s;
  i = i + 1;
  <D.5488>:
  if (i < n) goto <D.5487>; else goto <D.5485>;
  <D.5485>:
  D.5506 = s;
  goto <D.5507>;
  <D.5507>:
  return D.5506;
}



;; Function main (main, funcdef_no=4, decl_uid=5491, cgraph_uid=5, symbol_order=4)

int main (int argc, char * * argv)
{
  int i;
  int err;
  int n;
  int D.5510;

  _1 = argv + 8;
  _2 = *_1;
  n = atoi (_2);
  err = 0;
  if (argc <= 1) goto <D.5508>; else goto <D.5509>;
  <D.5508>:
  D.5510 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.5527>;
  <D.5509>:
  _3 = get (-1);
  if (_3 < 0) goto <D.5511>; else goto <D.5512>;
  <D.5511>:
  D.5510 = 2;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.5527>;
  <D.5512>:
  _4 = get (-2);
  if (_4 < 0) goto <D.5513>; else goto <D.5514>;
  <D.5513>:
  D.5510 = 3;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.5527>;
  <D.5514>:
  _5 = get (-3);
  if (_5 < 0) goto <D.5515>; else goto <D.5516>;
  <D.5515>:
  D.5510 = 4;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.5527>;
  <D.5516>:
  i = 0;
  goto <D.5503>;
  <D.5502>:
  err = get (i);
  if (err < 0) goto <D.5517>; else goto <D.5518>;
  <D.5517>:
  // predicted unlikely by goto predictor.
  goto fail;
  <D.5518>:
  _6 = i + 1;
  err = get (_6);
  if (err < 0) goto <D.5519>; else goto <D.5520>;
  <D.5519>:
  // predicted unlikely by goto predictor.
  goto fail;
  <D.5520>:
  goto <D.5500>;
  <D.5501>:
  put (err);
  <D.5500>:
  _7 = i + 2;
  err = get (_7);
  if (err >= 0) goto <D.5501>; else goto <D.5499>;
  <D.5499>:
  if (err == -35) goto <D.5521>; else goto <D.5522>;
  <D.5521>:
  // predicted unlikely by continue predictor.
  goto <D.5498>;
  <D.5522>:
  if (err == -541478725) goto <D.5523>; else goto <D.5524>;
  <D.5523>:
  goto <D.5497>;
  <D.5524>:
  if (err < 0) goto <D.5525>; else goto <D.5526>;
  <D.5525>:
  // predicted unlikely by goto predictor.
  goto fail;
  <D.5526>:
  <D.5498>:
  i = i + 1;
  <D.5503>:
  if (i < n) goto <D.5502>; else goto <D.5497>;
  <D.5497>:
  D.5510 = 0;
  goto <D.5527>;
  fail:
  put (err);
  D.5510 = 1;
  goto <D.5527>;
  D.5510 = 0;
  goto <D.5527>;
  <D.5527>:
  return D.5510;
}


