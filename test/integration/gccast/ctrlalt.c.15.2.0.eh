
;; Function fill (fill, funcdef_no=3, decl_uid=5482, cgraph_uid=4, symbol_order=3)

int fill (int * f, int n)
{
  int i;
  int s;
  int D.5531;
  int D.5528;

  s = 0;
  i = 0;
  goto <D.5489>;
  <D.5488>:
  D.5528 = get (i);
  s = D.5528 + s;
  i = i + 1;
  <D.5489>:
  if (i < n) goto <D.5488>; else goto <D.5486>;
  <D.5486>:
  _1 = get (n);
  *f = _1;
  _2 = *f;
  if (_2 < 0) goto <D.5529>; else goto <D.5530>;
  <D.5529>:
  abort ();
  <D.5530>:
  D.5531 = s;
  goto <D.5532>;
  <D.5532>:
  return D.5531;
}



;; Function drive (drive, funcdef_no=4, decl_uid=5491, cgraph_uid=5, symbol_order=4)

int drive (int n)
{
  int finished;
  int r;
  int D.5536;
  int D.5533;

  r = 0;
  <D.5497>:
  finished = 0;
  put (r);
  D.5533 = fill (&finished, n);
  r = D.5533 + r;
  finished.0_1 = finished;
  if (finished.0_1 != 0) goto <D.5534>; else goto <D.5535>;
  <D.5534>:
  goto <D.5539>;
  <D.5535>:
  finished = {CLOBBER(eos)};
  goto <D.5538>;
  <D.5539>:
  finished = {CLOBBER(eos)};
  goto <D.5495>;
  <D.5538>:
  goto <D.5497>;
  <D.5495>:
  D.5536 = r;
  goto <D.5537>;
  <D.5537>:
  return D.5536;
}



;; Function plain_abort (plain_abort, funcdef_no=5, decl_uid=5499, cgraph_uid=6, symbol_order=5)

int plain_abort (int x)
{
  int D.5542;

  if (x == 3) goto <D.5540>; else goto <D.5541>;
  <D.5540>:
  abort ();
  <D.5541>:
  put (x);
  D.5542 = x + 1;
  goto <D.5543>;
  <D.5543>:
  return D.5542;
}



;; Function big_f (big_f, funcdef_no=6, decl_uid=5505, cgraph_uid=7, symbol_order=6)

int big_f (int a)
{
  char b2[64];
  char buf[1024];
  int D.5544;

  use_f (&buf, a);
  use_f (&b2, a);
  _1 = buf[0];
  _2 = (int) _1;
  _3 = b2[1];
  _4 = (int) _3;
  D.5544 = _2 + _4;
  goto <D.5546>;
  <D.5546>:
  buf = {CLOBBER(eos)};
  b2 = {CLOBBER(eos)};
  goto <D.5545>;
  <D.5545>:
  return D.5544;
}



;; Function small_f (small_f, funcdef_no=7, decl_uid=5510, cgraph_uid=8, symbol_order=7)

int small_f (int a)
{
  char buf[16];
  int D.5547;

  use_f (&buf, a);
  _1 = buf[0];
  D.5547 = (int) _1;
  goto <D.5549>;
  <D.5549>:
  buf = {CLOBBER(eos)};
  goto <D.5548>;
  <D.5548>:
  return D.5547;
}



;; Function no_inlined (no_inlined, funcdef_no=8, decl_uid=5514, cgraph_uid=9, symbol_order=8)

int no_inlined (int x)
{
  int r;
  char own[8];
  int D.5551;
  int D.5550;

  use_f (&own, x);
  r = 0;
  D.5550 = big_f (x);
  r = D.5550 + r;
  _1 = own[0];
  _2 = (int) _1;
  D.5551 = r + _2;
  goto <D.5553>;
  <D.5553>:
  own = {CLOBBER(eos)};
  goto <D.5552>;
  <D.5552>:
  return D.5551;
}



;; Function with_inlined (with_inlined, funcdef_no=9, decl_uid=5519, cgraph_uid=10, symbol_order=9)

int with_inlined (int x)
{
  int r;
  char own[8];
  int D.5555;
  int D.5554;

  use_f (&own, x);
  r = big_f (x);
  D.5554 = small_f (x);
  r = D.5554 + r;
  _1 = own[0];
  _2 = (int) _1;
  D.5555 = r + _2;
  goto <D.5557>;
  <D.5557>:
  own = {CLOBBER(eos)};
  goto <D.5556>;
  <D.5556>:
  return D.5555;
}



;; Function only_big (only_big, funcdef_no=10, decl_uid=5524, cgraph_uid=11, symbol_order=10)

int only_big (int x)
{
  int r;
  int D.5558;

  r = big_f (x);
  D.5558 = r;
  goto <D.5559>;
  <D.5559>:
  return D.5558;
}


