
;; Function cold_branch (cold_branch, funcdef_no=3, decl_uid=5483, cgraph_uid=4, symbol_order=3)

int cold_branch (int x)
{
  int D.5542;

  if (x > 10) goto <D.5540>; else goto <D.5541>;
  <D.5540>:
  report (x);
  <D.5541>:
  D.5542 = x + 1;
  goto <D.5543>;
  <D.5543>:
  return D.5542;
}



;; Function abort_branch (abort_branch, funcdef_no=4, decl_uid=5486, cgraph_uid=5, symbol_order=4)

int abort_branch (int x)
{
  int D.5546;

  if (x < 0) goto <D.5544>; else goto <D.5545>;
  <D.5544>:
  put (x);
  abort ();
  <D.5545>:
  D.5546 = x * 2;
  goto <D.5547>;
  <D.5547>:
  return D.5546;
}



;; Function nested_always (nested_always, funcdef_no=5, decl_uid=5490, cgraph_uid=6, symbol_order=5)

int nested_always (int n, int m)
{
  int j;
  int i;
  int s;
  int D.5549;
  int D.5548;

  s = 0;
  i = 0;
  goto <D.5502>;
  <D.5501>:
  j = 0;
  goto <D.5500>;
  <D.5499>:
  _1 = i + j;
  D.5548 = get (_1);
  s = D.5548 + s;
  j = j + 1;
  <D.5500>:
  if (j < m) goto <D.5499>; else goto <D.5497>;
  <D.5497>:
  i = i + 1;
  <D.5502>:
  if (i < n) goto <D.5501>; else goto <D.5495>;
  <D.5495>:
  D.5549 = s;
  goto <D.5550>;
  <D.5550>:
  return D.5549;
}



;; Function nested_guarded (nested_guarded, funcdef_no=6, decl_uid=5505, cgraph_uid=7, symbol_order=6)

int nested_guarded (int n, int m)
{
  int j;
  int i;
  int s;
  int D.5554;
  int D.5553;

  s = 0;
  i = 0;
  goto <D.5517>;
  <D.5516>:
  _1 = get (i);
  if (_1 != 0) goto <D.5551>; else goto <D.5552>;
  <D.5551>:
  j = 0;
  goto <D.5515>;
  <D.5514>:
  D.5553 = get (j);
  s = D.5553 + s;
  j = j + 1;
  <D.5515>:
  if (j < m) goto <D.5514>; else goto <D.5512>;
  <D.5512>:
  <D.5552>:
  put (i);
  i = i + 1;
  <D.5517>:
  if (i < n) goto <D.5516>; else goto <D.5510>;
  <D.5510>:
  D.5554 = s;
  goto <D.5555>;
  <D.5555>:
  return D.5554;
}



;; Function two_inner (two_inner, funcdef_no=7, decl_uid=5520, cgraph_uid=8, symbol_order=7)

int two_inner (int n, int m)
{
  int k;
  int r;
  int j;
  int i;
  int s;
  int D.5561;
  int D.5558;

  s = 0;
  i = 0;
  goto <D.5538>;
  <D.5537>:
  j = 0;
  goto <D.5532>;
  <D.5531>:
  r = get (j);
  if (r < 0) goto <D.5556>; else goto <D.5557>;
  <D.5556>:
  D.5558 = -1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.5562>;
  <D.5557>:
  if (r != 0) goto <D.5559>; else goto <D.5560>;
  <D.5559>:
  goto <D.5529>;
  <D.5560>:
  j = j + 1;
  <D.5532>:
  if (j < m) goto <D.5531>; else goto <D.5529>;
  <D.5529>:
  k = 0;
  goto <D.5536>;
  <D.5535>:
  D.5561 = get (k);
  s = D.5561 + s;
  k = k + 1;
  <D.5536>:
  if (k < m) goto <D.5535>; else goto <D.5533>;
  <D.5533>:
  i = i + 1;
  <D.5538>:
  if (i < n) goto <D.5537>; else goto <D.5527>;
  <D.5527>:
  D.5558 = s;
  goto <D.5562>;
  <D.5562>:
  return D.5558;
}


