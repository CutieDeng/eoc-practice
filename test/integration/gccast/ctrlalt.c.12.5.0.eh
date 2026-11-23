
;; Function fill (fill, funcdef_no=3, decl_uid=4625, cgraph_uid=4, symbol_order=3)

int fill (int * f, int n)
{
  int i;
  int s;
  int D.4674;
  int D.4671;

  s = 0;
  i = 0;
  goto <D.4632>;
  <D.4631>:
  D.4671 = get (i);
  s = D.4671 + s;
  i = i + 1;
  <D.4632>:
  if (i < n) goto <D.4631>; else goto <D.4629>;
  <D.4629>:
  _1 = get (n);
  *f = _1;
  _2 = *f;
  if (_2 < 0) goto <D.4672>; else goto <D.4673>;
  <D.4672>:
  abort ();
  <D.4673>:
  D.4674 = s;
  goto <D.4675>;
  <D.4675>:
  return D.4674;
}



;; Function drive (drive, funcdef_no=4, decl_uid=4634, cgraph_uid=5, symbol_order=4)

int drive (int n)
{
  int finished;
  int r;
  int D.4679;
  int D.4676;

  r = 0;
  <D.4640>:
  finished = 0;
  put (r);
  D.4676 = fill (&finished, n);
  r = D.4676 + r;
  finished.0_1 = finished;
  if (finished.0_1 != 0) goto <D.4677>; else goto <D.4678>;
  <D.4677>:
  goto <D.4682>;
  <D.4678>:
  finished = {CLOBBER(eol)};
  goto <D.4681>;
  <D.4682>:
  finished = {CLOBBER(eol)};
  goto <D.4638>;
  <D.4681>:
  goto <D.4640>;
  <D.4638>:
  D.4679 = r;
  goto <D.4680>;
  <D.4680>:
  return D.4679;
}



;; Function plain_abort (plain_abort, funcdef_no=5, decl_uid=4642, cgraph_uid=6, symbol_order=5)

int plain_abort (int x)
{
  int D.4685;

  if (x == 3) goto <D.4683>; else goto <D.4684>;
  <D.4683>:
  abort ();
  <D.4684>:
  put (x);
  D.4685 = x + 1;
  goto <D.4686>;
  <D.4686>:
  return D.4685;
}



;; Function big_f (big_f, funcdef_no=6, decl_uid=4648, cgraph_uid=7, symbol_order=6)

int big_f (int a)
{
  char b2[64];
  char buf[1024];
  int D.4687;

  use_f (&buf, a);
  use_f (&b2, a);
  _1 = buf[0];
  _2 = (int) _1;
  _3 = b2[1];
  _4 = (int) _3;
  D.4687 = _2 + _4;
  goto <D.4689>;
  <D.4689>:
  buf = {CLOBBER(eol)};
  b2 = {CLOBBER(eol)};
  goto <D.4688>;
  <D.4688>:
  return D.4687;
}



;; Function small_f (small_f, funcdef_no=7, decl_uid=4653, cgraph_uid=8, symbol_order=7)

int small_f (int a)
{
  char buf[16];
  int D.4690;

  use_f (&buf, a);
  _1 = buf[0];
  D.4690 = (int) _1;
  goto <D.4692>;
  <D.4692>:
  buf = {CLOBBER(eol)};
  goto <D.4691>;
  <D.4691>:
  return D.4690;
}



;; Function no_inlined (no_inlined, funcdef_no=8, decl_uid=4657, cgraph_uid=9, symbol_order=8)

int no_inlined (int x)
{
  int r;
  char own[8];
  int D.4694;
  int D.4693;

  use_f (&own, x);
  r = 0;
  D.4693 = big_f (x);
  r = D.4693 + r;
  _1 = own[0];
  _2 = (int) _1;
  D.4694 = r + _2;
  goto <D.4696>;
  <D.4696>:
  own = {CLOBBER(eol)};
  goto <D.4695>;
  <D.4695>:
  return D.4694;
}



;; Function with_inlined (with_inlined, funcdef_no=9, decl_uid=4662, cgraph_uid=10, symbol_order=9)

int with_inlined (int x)
{
  int r;
  char own[8];
  int D.4698;
  int D.4697;

  use_f (&own, x);
  r = big_f (x);
  D.4697 = small_f (x);
  r = D.4697 + r;
  _1 = own[0];
  _2 = (int) _1;
  D.4698 = r + _2;
  goto <D.4700>;
  <D.4700>:
  own = {CLOBBER(eol)};
  goto <D.4699>;
  <D.4699>:
  return D.4698;
}



;; Function only_big (only_big, funcdef_no=10, decl_uid=4667, cgraph_uid=11, symbol_order=10)

int only_big (int x)
{
  int r;
  int D.4701;

  r = big_f (x);
  D.4701 = r;
  goto <D.4702>;
  <D.4702>:
  return D.4701;
}


