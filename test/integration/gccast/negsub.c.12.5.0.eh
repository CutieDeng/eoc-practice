
;; Function f_rest (f_rest, funcdef_no=3, decl_uid=4628, cgraph_uid=4, symbol_order=3)

long unsigned int f_rest (long unsigned int a, long unsigned int b)
{
  long unsigned int d;
  long unsigned int D.4646;

  d = a - b;
  use (d);
  D.4646 = 4096 - d;
  goto <D.4647>;
  <D.4647>:
  return D.4646;
}



;; Function pick (pick, funcdef_no=4, decl_uid=4633, cgraph_uid=5, symbol_order=4)

int pick (const char * * out, int k)
{
  int i;
  int D.4650;

  i = 0;
  goto <D.4639>;
  <D.4638>:
  _1 = next ();
  if (k == _1) goto <D.4648>; else goto <D.4649>;
  <D.4648>:
  _2 = names[i];
  *out = _2;
  D.4650 = 0;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4651>;
  <D.4649>:
  i = i + 1;
  <D.4639>:
  if (i <= 3) goto <D.4638>; else goto <D.4636>;
  <D.4636>:
  D.4650 = -1;
  goto <D.4651>;
  <D.4651>:
  return D.4650;
}



;; Function main (main, funcdef_no=5, decl_uid=4642, cgraph_uid=6, symbol_order=5)

int main (int argc, char * * argv)
{
  const char * name;
  int D.4658;

  if (argc <= 1) goto <D.4652>; else goto <D.4653>;
  <D.4652>:
  exit (0);
  <D.4653>:
  if (argc > 5) goto <D.4654>; else goto <D.4655>;
  <D.4654>:
  exit (1);
  <D.4655>:
  _1 = pick (&name, argc);
  if (_1 < 0) goto <D.4656>; else goto <D.4657>;
  <D.4656>:
  D.4658 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4660>;
  <D.4657>:
  name.0_2 = name;
  uses (name.0_2);
  D.4658 = 0;
  goto <D.4660>;
  <D.4660>:
  name = {CLOBBER(eol)};
  goto <D.4659>;
  D.4658 = 0;
  goto <D.4659>;
  <D.4659>:
  return D.4658;
}


