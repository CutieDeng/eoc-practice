
;; Function main (main, funcdef_no=1, decl_uid=4476, cgraph_uid=2, symbol_order=1)

int main (int argc, char * * argv)
{
  const char * b;
  const char * a;
  const char * name;
  int D.4484;

  if (argc <= 2) goto <D.4482>; else goto <D.4483>;
  <D.4482>:
  _1 = *argv;
  use (_1);
  D.4484 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4488>;
  <D.4483>:
  a = MEM[(char * *)argv + 8B];
  b = MEM[(char * *)argv + 16B];
  _2 = pick (&name);
  if (_2 < 0) goto <D.4485>; else goto <D.4486>;
  <D.4485>:
  D.4484 = 2;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4488>;
  <D.4486>:
  use (a);
  use (b);
  name.0_3 = name;
  use (name.0_3);
  D.4484 = 0;
  goto <D.4488>;
  <D.4488>:
  name = {CLOBBER(eos)};
  goto <D.4487>;
  D.4484 = 0;
  goto <D.4487>;
  <D.4487>:
  return D.4484;
}



;; Function pick (pick, funcdef_no=0, decl_uid=4467, cgraph_uid=1, symbol_order=0)

int pick (const char * * out)
{
  int i;
  int D.4491;

  i = 0;
  goto <D.4473>;
  <D.4472>:
  _1 = next ();
  if (i == _1) goto <D.4489>; else goto <D.4490>;
  <D.4489>:
  _2 = names[i];
  *out = _2;
  D.4491 = 0;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4492>;
  <D.4490>:
  i = i + 1;
  <D.4473>:
  if (i <= 3) goto <D.4472>; else goto <D.4470>;
  <D.4470>:
  D.4491 = -1;
  goto <D.4492>;
  <D.4492>:
  return D.4491;
}


