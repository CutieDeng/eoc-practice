
;; Function rows (rows, funcdef_no=0, decl_uid=3610, cgraph_uid=1, symbol_order=0)

void rows (const int * m, int n)
{
  int k;
  int s;
  int r;

  r = 0;
  goto <D.3622>;
  <D.3621>:
  s = 0;
  k = 0;
  goto <D.3620>;
  <D.3619>:
  _1 = r * 4;
  _2 = k + _1;
  _3 = (long unsigned int) _2;
  _4 = _3 * 4;
  _5 = m + _4;
  _6 = *_5;
  s = s + _6;
  k = k + 1;
  <D.3620>:
  if (k <= 3) goto <D.3619>; else goto <D.3617>;
  <D.3617>:
  use (s);
  r = r + 1;
  <D.3622>:
  if (r < n) goto <D.3621>; else goto <D.3615>;
  <D.3615>:
  return;
}



;; Function plane (plane, funcdef_no=1, decl_uid=3627, cgraph_uid=2, symbol_order=1)

void plane (unsigned char * d, int ls, int w, int h)
{
  int x;
  int y;
  int i;

  i = 0;
  goto <D.3643>;
  <D.3642>:
  y = 0;
  goto <D.3641>;
  <D.3640>:
  x = 0;
  goto <D.3639>;
  <D.3638>:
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
  <D.3639>:
  if (x < w) goto <D.3638>; else goto <D.3636>;
  <D.3636>:
  y = y + 1;
  <D.3641>:
  if (y < h) goto <D.3640>; else goto <D.3634>;
  <D.3634>:
  sink (d);
  i = i + 1;
  <D.3643>:
  if (i <= 49) goto <D.3642>; else goto <D.3632>;
  <D.3632>:
  return;
}



;; Function cols (cols, funcdef_no=2, decl_uid=3647, cgraph_uid=3, symbol_order=2)

long int cols (const long int * m, long int n, long int stride)
{
  long int r;
  long int c;
  long int t;
  long int D.3661;

  t = 0;
  c = 0;
  goto <D.3659>;
  <D.3658>:
  r = 0;
  goto <D.3657>;
  <D.3656>:
  _1 = r * stride;
  _2 = c + _1;
  _3 = (long unsigned int) _2;
  _4 = _3 * 8;
  _5 = m + _4;
  _6 = *_5;
  t = t + _6;
  r = r + 1;
  <D.3657>:
  if (r <= 7) goto <D.3656>; else goto <D.3654>;
  <D.3654>:
  c = c + 1;
  <D.3659>:
  if (c < n) goto <D.3658>; else goto <D.3652>;
  <D.3652>:
  D.3661 = t;
  goto <D.3662>;
  <D.3662>:
  return D.3661;
}


