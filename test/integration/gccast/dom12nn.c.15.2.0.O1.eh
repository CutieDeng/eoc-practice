
;; Function step (step, funcdef_no=1, decl_uid=4483, cgraph_uid=2, symbol_order=1)

void step (int k)
{
  struct fr * g;
  int n;
  struct fr * f;

  f = get ();
  n = f->n;
  g = fill_once (f, k);
  if (g != 0B) goto <D.4489>; else goto <D.4490>;
  <D.4489>:
  other (g);
  <D.4490>:
  sink (n);
  return;
}



;; Function fill_once (fill_once, funcdef_no=0, decl_uid=4474, cgraph_uid=1, symbol_order=0)

struct fr * fill_once (struct fr * f, int k)
{
  int i;
  int * q;
  struct fr * D.4493;

  if (k > 3) goto <D.4491>; else goto <D.4492>;
  <D.4491>:
  D.4493 = 0B;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4494>;
  <D.4492>:
  q = f->data;
  i = 0;
  goto <D.4481>;
  <D.4480>:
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
  <D.4481>:
  _10 = f->n;
  if (i < _10) goto <D.4480>; else goto <D.4478>;
  <D.4478>:
  sink (k);
  D.4493 = f;
  goto <D.4494>;
  <D.4494>:
  return D.4493;
}


