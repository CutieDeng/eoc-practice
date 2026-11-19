
;; Function find (find, funcdef_no=0, decl_uid=4471, cgraph_uid=1, symbol_order=0)

int find (int k)
{
  int i;
  int D.4503;

  i = 0;
  goto <D.4477>;
  <D.4476>:
  _1 = tab[i];
  if (k == _1) goto <D.4501>; else goto <D.4502>;
  <D.4501>:
  D.4503 = i;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4504>;
  <D.4502>:
  i = i + 1;
  <D.4477>:
  if (i <= 5) goto <D.4476>; else goto <D.4474>;
  <D.4474>:
  report (k);
  D.4503 = -1;
  goto <D.4504>;
  <D.4504>:
  return D.4503;
}



;; Function f_load (f_load, funcdef_no=1, decl_uid=4479, cgraph_uid=2, symbol_order=1)

int f_load (int k)
{
  void * y;
  int r;
  void * x;
  void * c;
  int D.4507;

  c = 0B;
  use (&c);
  x = c;
  counter = k;
  r = find (k);
  if (r < 0) goto <D.4505>; else goto <D.4506>;
  <D.4505>:
  D.4507 = -1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4509>;
  <D.4506>:
  y = c;
  _1 = sink (x, r);
  _2 = sink (y, r);
  D.4507 = _1 + _2;
  goto <D.4509>;
  <D.4509>:
  c = {CLOBBER(eos)};
  goto <D.4508>;
  <D.4508>:
  return D.4507;
}



;; Function find2 (find2, funcdef_no=2, decl_uid=4486, cgraph_uid=3, symbol_order=2)

int find2 (int k)
{
  int i;
  int D.4512;

  i = 0;
  goto <D.4492>;
  <D.4491>:
  _1 = tab[i];
  if (k == _1) goto <D.4510>; else goto <D.4511>;
  <D.4510>:
  D.4512 = i;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4513>;
  <D.4511>:
  i = i + 1;
  <D.4492>:
  if (i <= 5) goto <D.4491>; else goto <D.4489>;
  <D.4489>:
  report (k);
  D.4512 = -1;
  goto <D.4513>;
  <D.4513>:
  return D.4512;
}



;; Function f_load2 (f_load2, funcdef_no=3, decl_uid=4494, cgraph_uid=4, symbol_order=3)

int f_load2 (int k)
{
  void * y;
  int r;
  void * x;
  void * c;
  int D.4516;

  c = 0B;
  use (&c);
  x = c;
  r = find2 (k);
  if (r < 0) goto <D.4514>; else goto <D.4515>;
  <D.4514>:
  D.4516 = -1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4518>;
  <D.4515>:
  y = c;
  _1 = sink (x, r);
  _2 = sink (y, r);
  D.4516 = _1 + _2;
  goto <D.4518>;
  <D.4518>:
  c = {CLOBBER(eos)};
  goto <D.4517>;
  <D.4517>:
  return D.4516;
}


