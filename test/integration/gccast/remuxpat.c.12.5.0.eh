
;; Function logp (logp, funcdef_no=1, decl_uid=3634, cgraph_uid=2, symbol_order=1)

void logp (const struct tb * t, long int a, long int b, long int c)
{
  char z[32];
  char y[32];
  char x[32];

  _1 = fmt1 (&x, a, t);
  _2 = fmt1 (&y, b, t);
  _3 = fmt1 (&z, c, t);
  out ("x", _1, _2, _3);
  x = {CLOBBER(eol)};
  y = {CLOBBER(eol)};
  z = {CLOBBER(eol)};
  return;
}



;; Function fmt1 (fmt1, funcdef_no=0, decl_uid=3628, cgraph_uid=1, symbol_order=0)

char * fmt1 (char * buf, long int ts, const struct tb * tb)
{
  char * D.3655;

  D.3655 = fmt2 (buf, ts, *tb);
  goto <D.3656>;
  <D.3656>:
  return D.3655;
}



;; Function loop_nb (loop_nb, funcdef_no=2, decl_uid=3641, cgraph_uid=3, symbol_order=2)

int loop_nb (struct ctx * c, int * m)
{
  int i;
  int s;
  int D.3657;

  s = 0;
  i = 0;
  goto <D.3648>;
  <D.3647>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = m + _2;
  _4 = *_3;
  s = s + _4;
  i = i + 1;
  <D.3648>:
  _5 = c->nb;
  i.0_6 = (unsigned int) i;
  if (_5 > i.0_6) goto <D.3647>; else goto <D.3645>;
  <D.3645>:
  D.3657 = s;
  goto <D.3658>;
  <D.3658>:
  return D.3657;
}



;; Function open_pb (open_pb, funcdef_no=3, decl_uid=3650, cgraph_uid=4, symbol_order=3)

int open_pb (int flag)
{
  void * * p;
  struct ctx * c;
  int D.3661;

  c = gctx;
  p = &c->pb;
  if (flag != 0) goto <D.3659>; else goto <D.3660>;
  <D.3659>:
  sink (p);
  <D.3660>:
  D.3661 = open_io (p);
  goto <D.3662>;
  <D.3662>:
  return D.3661;
}


