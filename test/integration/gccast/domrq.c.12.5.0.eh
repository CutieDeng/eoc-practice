
;; Function frames (frames, funcdef_no=0, decl_uid=3616, cgraph_uid=1, symbol_order=0)

void frames (struct F * f, float tincr)
{
  int j;
  short int * s;
  int i;
  float t;

  t = 0.0;
  i = 0;
  goto <D.3629>;
  <D.3628>:
  _1 = writable (f);
  if (_1 < 0) goto <D.3631>; else goto <D.3632>;
  <D.3631>:
  die ();
  <D.3632>:
  s = f->data;
  j = 0;
  goto <D.3627>;
  <D.3626>:
  _2 = t * 1.0e+4;
  _3 = (int) _2;
  _4 = j * 2;
  _5 = (long unsigned int) _4;
  _6 = _5 * 2;
  _7 = s + _6;
  _8 = (short int) _3;
  *_7 = _8;
  _9 = j * 2;
  _10 = (long unsigned int) _9;
  _11 = _10 * 2;
  _12 = s + _11;
  _13 = j * 2;
  _14 = (sizetype) _13;
  _15 = _14 + 1;
  _16 = _15 * 2;
  _17 = s + _16;
  _18 = *_12;
  *_17 = _18;
  t = t + tincr;
  j = j + 1;
  <D.3627>:
  _19 = f->n;
  if (j < _19) goto <D.3626>; else goto <D.3624>;
  <D.3624>:
  encode (f);
  i = i + 1;
  <D.3629>:
  if (i <= 199) goto <D.3628>; else goto <D.3622>;
  <D.3622>:
  return;
}


