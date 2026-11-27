
;; Function show (show, funcdef_no=0, decl_uid=3611, cgraph_uid=1, symbol_order=0)

void show (int * * devs, int verbose)
{
  int r;
  unsigned char path[8];
  int j;
  int i;
  int * dev;

  i = 0;
  j = 0;
  goto <D.3619>;
  <D.3624>:
  _1 = *dev;
  _2 = (long unsigned int) _1;
  r = get (0B, _2);
  if (r < 0) goto <D.3626>; else goto <D.3627>;
  <D.3626>:
  out (-2);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3634>;
  <D.3627>:
  out (r);
  r = get (&path, 8);
  if (r > 0) goto <D.3628>; else goto <D.3629>;
  <D.3628>:
  _3 = path[0];
  _4 = (int) _3;
  out (_4);
  j = 1;
  goto <D.3623>;
  <D.3622>:
  _5 = path[j];
  _6 = (int) _5;
  out (_6);
  j = j + 1;
  <D.3623>:
  if (j < r) goto <D.3622>; else goto <D.3620>;
  <D.3620>:
  <D.3629>:
  if (verbose != 0) goto <D.3630>; else goto <D.3631>;
  <D.3630>:
  out (-1);
  <D.3631>:
  <D.3619>:
  i.0_7 = i;
  i = i.0_7 + 1;
  _8 = (long unsigned int) i.0_7;
  _9 = _8 * 8;
  _10 = devs + _9;
  dev = *_10;
  if (dev != 0B) goto <D.3624>; else goto <D.3618>;
  <D.3618>:
  path = {CLOBBER(eol)};
  goto <D.3633>;
  <D.3634>:
  path = {CLOBBER(eol)};
  goto <D.3632>;
  <D.3633>:
  <D.3632>:
  return;
}


