
;; Function f_rest (f_rest, funcdef_no=3, decl_uid=5485, cgraph_uid=4, symbol_order=3)

long unsigned int f_rest (long unsigned int a, long unsigned int b)
{
  long unsigned int d;
  long unsigned int D.5503;

  d = a - b;
  use (d);
  D.5503 = 4096 - d;
  goto <D.5504>;
  <D.5504>:
  return D.5503;
}



;; Function pick (pick, funcdef_no=4, decl_uid=5490, cgraph_uid=5, symbol_order=4)

int pick (const char * * out, int k)
{
  int i;
  int D.5507;

  i = 0;
  goto <D.5496>;
  <D.5495>:
  _1 = next ();
  if (k == _1) goto <D.5505>; else goto <D.5506>;
  <D.5505>:
  _2 = names[i];
  *out = _2;
  D.5507 = 0;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.5508>;
  <D.5506>:
  i = i + 1;
  <D.5496>:
  if (i <= 3) goto <D.5495>; else goto <D.5493>;
  <D.5493>:
  D.5507 = -1;
  goto <D.5508>;
  <D.5508>:
  return D.5507;
}



;; Function main (main, funcdef_no=5, decl_uid=5499, cgraph_uid=6, symbol_order=5)

int main (int argc, char * * argv)
{
  const char * name;
  int D.5515;

  if (argc <= 1) goto <D.5509>; else goto <D.5510>;
  <D.5509>:
  exit (0);
  <D.5510>:
  if (argc > 5) goto <D.5511>; else goto <D.5512>;
  <D.5511>:
  exit (1);
  <D.5512>:
  _1 = pick (&name, argc);
  if (_1 < 0) goto <D.5513>; else goto <D.5514>;
  <D.5513>:
  D.5515 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.5517>;
  <D.5514>:
  name.0_2 = name;
  uses (name.0_2);
  D.5515 = 0;
  goto <D.5517>;
  <D.5517>:
  name = {CLOBBER(eos)};
  goto <D.5516>;
  D.5515 = 0;
  goto <D.5516>;
  <D.5516>:
  return D.5515;
}


