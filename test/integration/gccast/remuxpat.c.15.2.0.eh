
;; Function logp (logp, funcdef_no=1, decl_uid=4491, cgraph_uid=2, symbol_order=1)

void logp (const struct tb * t, long int a, long int b, long int c)
{
  char z[32];
  char y[32];
  char x[32];

  _1 = fmt1 (&x, a, t);
  _2 = fmt1 (&y, b, t);
  _3 = fmt1 (&z, c, t);
  out ("x", _1, _2, _3);
  x = {CLOBBER(eos)};
  y = {CLOBBER(eos)};
  z = {CLOBBER(eos)};
  return;
}



;; Function fmt1 (fmt1, funcdef_no=0, decl_uid=4485, cgraph_uid=1, symbol_order=0)

char * fmt1 (char * buf, long int ts, const struct tb * tb)
{
  char * D.4512;

  D.4512 = fmt2 (buf, ts, *tb);
  goto <D.4513>;
  <D.4513>:
  return D.4512;
}



;; Function loop_nb (loop_nb, funcdef_no=2, decl_uid=4498, cgraph_uid=3, symbol_order=2)

int loop_nb (struct ctx * c, int * m)
{
  int i;
  int s;
  int D.4514;

  s = 0;
  i = 0;
  goto <D.4505>;
  <D.4504>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = m + _2;
  _4 = *_3;
  s = s + _4;
  i = i + 1;
  <D.4505>:
  _5 = c->nb;
  i.0_6 = (unsigned int) i;
  if (_5 > i.0_6) goto <D.4504>; else goto <D.4502>;
  <D.4502>:
  D.4514 = s;
  goto <D.4515>;
  <D.4515>:
  return D.4514;
}



;; Function open_pb (open_pb, funcdef_no=3, decl_uid=4507, cgraph_uid=4, symbol_order=3)

int open_pb (int flag)
{
  void * * p;
  struct ctx * c;
  int D.4518;

  c = gctx;
  p = &c->pb;
  if (flag != 0) goto <D.4516>; else goto <D.4517>;
  <D.4516>:
  sink (p);
  <D.4517>:
  D.4518 = open_io (p);
  goto <D.4519>;
  <D.4519>:
  return D.4518;
}


