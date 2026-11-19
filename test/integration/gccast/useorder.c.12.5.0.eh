
;; Function pick (pick, funcdef_no=0, decl_uid=3610, cgraph_uid=1, symbol_order=0)

int pick (const char * * out)
{
  int i;
  int D.3627;

  i = 0;
  goto <D.3616>;
  <D.3615>:
  _1 = next ();
  if (i == _1) goto <D.3625>; else goto <D.3626>;
  <D.3625>:
  _2 = names[i];
  *out = _2;
  D.3627 = 0;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3628>;
  <D.3626>:
  i = i + 1;
  <D.3616>:
  if (i <= 3) goto <D.3615>; else goto <D.3613>;
  <D.3613>:
  D.3627 = -1;
  goto <D.3628>;
  <D.3628>:
  return D.3627;
}



;; Function main (main, funcdef_no=1, decl_uid=3619, cgraph_uid=2, symbol_order=1)

int main (int argc, char * * argv)
{
  const char * b;
  const char * a;
  const char * name;
  int D.3631;

  if (argc <= 2) goto <D.3629>; else goto <D.3630>;
  <D.3629>:
  _1 = *argv;
  use (_1);
  D.3631 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3635>;
  <D.3630>:
  a = MEM[(char * *)argv + 8B];
  b = MEM[(char * *)argv + 16B];
  _2 = pick (&name);
  if (_2 < 0) goto <D.3632>; else goto <D.3633>;
  <D.3632>:
  D.3631 = 2;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3635>;
  <D.3633>:
  use (a);
  use (b);
  name.0_3 = name;
  use (name.0_3);
  D.3631 = 0;
  goto <D.3635>;
  <D.3635>:
  name = {CLOBBER(eol)};
  goto <D.3634>;
  D.3631 = 0;
  goto <D.3634>;
  <D.3634>:
  return D.3631;
}


