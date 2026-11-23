
;; Function step (step, funcdef_no=1, decl_uid=3626, cgraph_uid=2, symbol_order=1)

void step (int k)
{
  struct fr * g;
  int n;
  struct fr * f;

  f = get ();
  n = f->n;
  g = fill_once (f, k);
  if (g != 0B) goto <D.3632>; else goto <D.3633>;
  <D.3632>:
  other (g);
  <D.3633>:
  sink (n);
  return;
}



;; Function fill_once (fill_once, funcdef_no=0, decl_uid=3617, cgraph_uid=1, symbol_order=0)

struct fr * fill_once (struct fr * f, int k)
{
  int i;
  int * q;
  struct fr * D.3636;

  if (k > 3) goto <D.3634>; else goto <D.3635>;
  <D.3634>:
  D.3636 = 0B;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3637>;
  <D.3635>:
  q = f->data;
  i = 0;
  goto <D.3624>;
  <D.3623>:
  _1 = f->t;
  _2 = _1 * 1.0e+2;
  _3 = (long unsigned int) i;
  _4 = _3 * 4;
  _5 = q + _4;
  _6 = (int) _2;
  *_5 = _6;
  _7 = f->t;
  _8 = f->dt;
  _9 = _7 + _8;
  f->t = _9;
  i = i + 1;
  <D.3624>:
  _10 = f->n;
  if (i < _10) goto <D.3623>; else goto <D.3621>;
  <D.3621>:
  sink (k);
  D.3636 = f;
  goto <D.3637>;
  <D.3637>:
  return D.3636;
}


