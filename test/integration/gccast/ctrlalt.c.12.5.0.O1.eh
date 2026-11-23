
;; Function drive (drive, funcdef_no=4, decl_uid=4634, cgraph_uid=5, symbol_order=4)

int drive (int n)
{
  int finished;
  int r;
  int D.4673;
  int D.4671;

  r = 0;
  <D.4640>:
  finished = 0;
  put (r);
  D.4671 = fill (&finished, n);
  r = D.4671 + r;
  finished.0_1 = finished;
  if (finished.0_1 != 0) goto <D.4676>; else goto <D.4672>;
  <D.4672>:
  finished = {CLOBBER(eol)};
  goto <D.4675>;
  <D.4676>:
  finished = {CLOBBER(eol)};
  goto <D.4638>;
  <D.4675>:
  goto <D.4640>;
  <D.4638>:
  D.4673 = r;
  goto <D.4674>;
  <D.4674>:
  return D.4673;
}



;; Function fill (fill, funcdef_no=3, decl_uid=4625, cgraph_uid=4, symbol_order=3)

int fill (int * f, int n)
{
  int i;
  int s;
  int D.4680;
  int D.4677;

  s = 0;
  i = 0;
  goto <D.4632>;
  <D.4631>:
  D.4677 = get (i);
  s = D.4677 + s;
  i = i + 1;
  <D.4632>:
  if (i < n) goto <D.4631>; else goto <D.4629>;
  <D.4629>:
  _1 = get (n);
  *f = _1;
  _2 = *f;
  if (_2 < 0) goto <D.4678>; else goto <D.4679>;
  <D.4678>:
  abort ();
  <D.4679>:
  D.4680 = s;
  goto <D.4681>;
  <D.4681>:
  return D.4680;
}



;; Function plain_abort (plain_abort, funcdef_no=5, decl_uid=4642, cgraph_uid=6, symbol_order=5)

int plain_abort (int x)
{
  int D.4684;

  if (x == 3) goto <D.4682>; else goto <D.4683>;
  <D.4682>:
  abort ();
  <D.4683>:
  put (x);
  D.4684 = x + 1;
  goto <D.4685>;
  <D.4685>:
  return D.4684;
}



;; Function no_inlined (no_inlined, funcdef_no=8, decl_uid=4657, cgraph_uid=9, symbol_order=8)

int no_inlined (int x)
{
  int r;
  char own[8];
  int D.4687;
  int D.4686;

  use_f (&own, x);
  r = 0;
  D.4686 = big_f (x);
  r = D.4686 + r;
  _1 = own[0];
  _2 = (int) _1;
  D.4687 = r + _2;
  goto <D.4689>;
  <D.4689>:
  own = {CLOBBER(eol)};
  goto <D.4688>;
  <D.4688>:
  return D.4687;
}



;; Function big_f (big_f, funcdef_no=6, decl_uid=4648, cgraph_uid=7, symbol_order=6)

int big_f (int a)
{
  char b2[64];
  char buf[1024];
  int D.4690;

  use_f (&buf, a);
  use_f (&b2, a);
  _1 = buf[0];
  _2 = (int) _1;
  _3 = b2[1];
  _4 = (int) _3;
  D.4690 = _2 + _4;
  goto <D.4692>;
  <D.4692>:
  buf = {CLOBBER(eol)};
  b2 = {CLOBBER(eol)};
  goto <D.4691>;
  <D.4691>:
  return D.4690;
}



;; Function with_inlined (with_inlined, funcdef_no=9, decl_uid=4662, cgraph_uid=10, symbol_order=9)

int with_inlined (int x)
{
  int r;
  char own[8];
  int D.4694;
  int D.4693;

  use_f (&own, x);
  r = big_f (x);
  D.4693 = small_f (x);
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



;; Function small_f (small_f, funcdef_no=7, decl_uid=4653, cgraph_uid=8, symbol_order=7)

int small_f (int a)
{
  char buf[16];
  int D.4697;

  use_f (&buf, a);
  _1 = buf[0];
  D.4697 = (int) _1;
  goto <D.4699>;
  <D.4699>:
  buf = {CLOBBER(eol)};
  goto <D.4698>;
  <D.4698>:
  return D.4697;
}



;; Function only_big (only_big, funcdef_no=10, decl_uid=4667, cgraph_uid=11, symbol_order=10)

int only_big (int x)
{
  int r;
  int D.4700;

  r = big_f (x);
  D.4700 = r;
  goto <D.4701>;
  <D.4701>:
  return D.4700;
}


