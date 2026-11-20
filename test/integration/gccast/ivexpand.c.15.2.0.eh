
;; Function f_fill (f_fill, funcdef_no=0, decl_uid=4469, cgraph_uid=1, symbol_order=0)

void f_fill (struct frame * f, int h, int w)
{
  int x;
  int y;
  int x;
  int y;
  int i;

  i = 0;
  goto <D.4495>;
  <D.4494>:
  y = 0;
  goto <D.4485>;
  <D.4484>:
  x = 0;
  goto <D.4483>;
  <D.4482>:
  _1 = (unsigned char) x;
  _2 = (unsigned char) y;
  _3 = _1 + _2;
  _4 = (unsigned char) i;
  _5 = _4 * 3;
  _6 = f->d0;
  _7 = f->l0;
  _8 = y * _7;
  _9 = x + _8;
  _10 = (sizetype) _9;
  _11 = _6 + _10;
  _12 = _3 + _5;
  *_11 = _12;
  x = x + 1;
  <D.4483>:
  if (x < w) goto <D.4482>; else goto <D.4480>;
  <D.4480>:
  y = y + 1;
  <D.4485>:
  if (y < h) goto <D.4484>; else goto <D.4478>;
  <D.4478>:
  y = 0;
  goto <D.4493>;
  <D.4492>:
  x = 0;
  goto <D.4491>;
  <D.4490>:
  _13 = (unsigned char) y;
  _14 = (unsigned char) i;
  _15 = _14 * 2;
  _16 = _13 + _15;
  _17 = f->d1;
  _18 = f->l1;
  _19 = y * _18;
  _20 = x + _19;
  _21 = (sizetype) _20;
  _22 = _17 + _21;
  _23 = _16 + 128;
  *_22 = _23;
  _24 = (unsigned char) x;
  _25 = (unsigned char) i;
  _26 = _25 * 5;
  _27 = _24 + _26;
  _28 = f->d1;
  _29 = f->l1;
  _30 = y * _29;
  _31 = x + _30;
  _32 = (sizetype) _31;
  _33 = _32 + 1;
  _34 = _28 + _33;
  _35 = _27 + 64;
  *_34 = _35;
  x = x + 1;
  <D.4491>:
  _36 = w / 2;
  if (x < _36) goto <D.4490>; else goto <D.4488>;
  <D.4488>:
  y = y + 1;
  <D.4493>:
  _37 = h / 2;
  if (y < _37) goto <D.4492>; else goto <D.4486>;
  <D.4486>:
  i = i + 1;
  <D.4495>:
  if (i <= 24) goto <D.4494>; else goto <D.4476>;
  <D.4476>:
  return;
}


