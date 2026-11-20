
;; Function frames (frames, funcdef_no=1, decl_uid=3637, cgraph_uid=2, symbol_order=1)

int frames (unsigned char * d, int ls)
{
  int i;
  int D.3663;

  i = 0;
  goto <D.3643>;
  <D.3642>:
  fill (d, ls, 320, 240, i);
  sink (d);
  i = i + 1;
  <D.3643>:
  if (i <= 99) goto <D.3642>; else goto <D.3640>;
  <D.3640>:
  D.3663 = 0;
  goto <D.3664>;
  <D.3664>:
  return D.3663;
}



;; Function fill (fill, funcdef_no=0, decl_uid=3613, cgraph_uid=1, symbol_order=0)

void fill (unsigned char * d, int ls, int w, int h, int i)
{
  int x;
  int y;
  int x;
  int y;

  y = 0;
  goto <D.3626>;
  <D.3625>:
  x = 0;
  goto <D.3624>;
  <D.3623>:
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
  <D.3624>:
  if (x < w) goto <D.3623>; else goto <D.3621>;
  <D.3621>:
  y = y + 1;
  <D.3626>:
  if (y < h) goto <D.3625>; else goto <D.3619>;
  <D.3619>:
  y = 0;
  goto <D.3634>;
  <D.3633>:
  x = 0;
  goto <D.3632>;
  <D.3631>:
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
  <D.3632>:
  _21 = w / 2;
  if (x < _21) goto <D.3631>; else goto <D.3629>;
  <D.3629>:
  y = y + 1;
  <D.3634>:
  _22 = h / 2;
  if (y < _22) goto <D.3633>; else goto <D.3627>;
  <D.3627>:
  return;
}



;; Function rows (rows, funcdef_no=3, decl_uid=3655, cgraph_uid=4, symbol_order=3)

void rows (const int * m, int n)
{
  int r;

  r = 0;
  goto <D.3661>;
  <D.3660>:
  _1 = r * 4;
  _2 = (long unsigned int) _1;
  _3 = _2 * 4;
  _4 = m + _3;
  _5 = sum4 (_4);
  use (_5);
  r = r + 1;
  <D.3661>:
  if (r < n) goto <D.3660>; else goto <D.3658>;
  <D.3658>:
  return;
}



;; Function sum4 (sum4, funcdef_no=2, decl_uid=3645, cgraph_uid=3, symbol_order=2)

int sum4 (const int * p)
{
  int k;
  int s;
  int D.3665;

  s = 0;
  k = 0;
  goto <D.3652>;
  <D.3651>:
  _1 = (long unsigned int) k;
  _2 = _1 * 4;
  _3 = p + _2;
  _4 = *_3;
  s = s + _4;
  k = k + 1;
  <D.3652>:
  if (k <= 3) goto <D.3651>; else goto <D.3649>;
  <D.3649>:
  D.3665 = s;
  goto <D.3666>;
  <D.3666>:
  return D.3665;
}


