
;; Function fill (fill, funcdef_no=0, decl_uid=4470, cgraph_uid=1, symbol_order=0)

void fill (unsigned char * d, int ls, int w, int h, int i)
{
  int x;
  int y;
  int x;
  int y;

  y = 0;
  goto <D.4483>;
  <D.4482>:
  x = 0;
  goto <D.4481>;
  <D.4480>:
  _1 = (unsigned char) x;
  _2 = (unsigned char) y;
  _3 = _1 + _2;
  _4 = (unsigned char) i;
  _5 = _4 * 3;
  _6 = y * ls;
  _7 = x + _6;
  _8 = (sizetype) _7;
  _9 = d + _8;
  _10 = _3 + _5;
  *_9 = _10;
  x = x + 1;
  <D.4481>:
  if (x < w) goto <D.4480>; else goto <D.4478>;
  <D.4478>:
  y = y + 1;
  <D.4483>:
  if (y < h) goto <D.4482>; else goto <D.4476>;
  <D.4476>:
  y = 0;
  goto <D.4491>;
  <D.4490>:
  x = 0;
  goto <D.4489>;
  <D.4488>:
  _11 = (unsigned char) y;
  _12 = (unsigned char) i;
  _13 = _12 * 2;
  _14 = _11 + _13;
  _15 = y * ls;
  _16 = x + _15;
  _17 = (sizetype) _16;
  _18 = _17 + 4096;
  _19 = d + _18;
  _20 = _14 + 128;
  *_19 = _20;
  x = x + 1;
  <D.4489>:
  _21 = w / 2;
  if (x < _21) goto <D.4488>; else goto <D.4486>;
  <D.4486>:
  y = y + 1;
  <D.4491>:
  _22 = h / 2;
  if (y < _22) goto <D.4490>; else goto <D.4484>;
  <D.4484>:
  return;
}



;; Function frames (frames, funcdef_no=1, decl_uid=4494, cgraph_uid=2, symbol_order=1)

int frames (unsigned char * d, int ls)
{
  int i;
  int D.4520;

  i = 0;
  goto <D.4500>;
  <D.4499>:
  fill (d, ls, 320, 240, i);
  sink (d);
  i = i + 1;
  <D.4500>:
  if (i <= 99) goto <D.4499>; else goto <D.4497>;
  <D.4497>:
  D.4520 = 0;
  goto <D.4521>;
  <D.4521>:
  return D.4520;
}



;; Function rows (rows, funcdef_no=3, decl_uid=4512, cgraph_uid=4, symbol_order=3)

void rows (const int * m, int n)
{
  int r;

  r = 0;
  goto <D.4518>;
  <D.4517>:
  _1 = r * 4;
  _2 = (long unsigned int) _1;
  _3 = _2 * 4;
  _4 = m + _3;
  _5 = sum4 (_4);
  use (_5);
  r = r + 1;
  <D.4518>:
  if (r < n) goto <D.4517>; else goto <D.4515>;
  <D.4515>:
  return;
}



;; Function sum4 (sum4, funcdef_no=2, decl_uid=4502, cgraph_uid=3, symbol_order=2)

int sum4 (const int * p)
{
  int k;
  int s;
  int D.4522;

  s = 0;
  k = 0;
  goto <D.4509>;
  <D.4508>:
  _1 = (long unsigned int) k;
  _2 = _1 * 4;
  _3 = p + _2;
  _4 = *_3;
  s = s + _4;
  k = k + 1;
  <D.4509>:
  if (k <= 3) goto <D.4508>; else goto <D.4506>;
  <D.4506>:
  D.4522 = s;
  goto <D.4523>;
  <D.4523>:
  return D.4522;
}


