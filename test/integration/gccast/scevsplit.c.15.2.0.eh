
;; Function show (show, funcdef_no=0, decl_uid=4468, cgraph_uid=1, symbol_order=0)

void show (int * * devs, int verbose)
{
  int r;
  unsigned char path[8];
  int j;
  int i;
  int * dev;

  i = 0;
  j = 0;
  goto <D.4476>;
  <D.4481>:
  _1 = *dev;
  _2 = (long unsigned int) _1;
  r = get (0B, _2);
  if (r < 0) goto <D.4483>; else goto <D.4484>;
  <D.4483>:
  out (-2);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4491>;
  <D.4484>:
  out (r);
  r = get (&path, 8);
  if (r > 0) goto <D.4485>; else goto <D.4486>;
  <D.4485>:
  _3 = path[0];
  _4 = (int) _3;
  out (_4);
  j = 1;
  goto <D.4480>;
  <D.4479>:
  _5 = path[j];
  _6 = (int) _5;
  out (_6);
  j = j + 1;
  <D.4480>:
  if (j < r) goto <D.4479>; else goto <D.4477>;
  <D.4477>:
  <D.4486>:
  if (verbose != 0) goto <D.4487>; else goto <D.4488>;
  <D.4487>:
  out (-1);
  <D.4488>:
  <D.4476>:
  i.0_7 = i;
  i = i.0_7 + 1;
  _8 = (long unsigned int) i.0_7;
  _9 = _8 * 8;
  _10 = devs + _9;
  dev = *_10;
  if (dev != 0B) goto <D.4481>; else goto <D.4475>;
  <D.4475>:
  path = {CLOBBER(eos)};
  goto <D.4490>;
  <D.4491>:
  path = {CLOBBER(eos)};
  goto <D.4489>;
  <D.4490>:
  <D.4489>:
  return;
}


