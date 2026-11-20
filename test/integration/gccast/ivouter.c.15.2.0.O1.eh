
;; Function rows (rows, funcdef_no=0, decl_uid=4467, cgraph_uid=1, symbol_order=0)

void rows (const int * m, int n)
{
  int k;
  int s;
  int r;

  r = 0;
  goto <D.4479>;
  <D.4478>:
  s = 0;
  k = 0;
  goto <D.4477>;
  <D.4476>:
  _1 = r * 4;
  _2 = k + _1;
  _3 = (long unsigned int) _2;
  _4 = _3 * 4;
  _5 = m + _4;
  _6 = *_5;
  s = s + _6;
  k = k + 1;
  <D.4477>:
  if (k <= 3) goto <D.4476>; else goto <D.4474>;
  <D.4474>:
  use (s);
  r = r + 1;
  <D.4479>:
  if (r < n) goto <D.4478>; else goto <D.4472>;
  <D.4472>:
  return;
}



;; Function plane (plane, funcdef_no=1, decl_uid=4484, cgraph_uid=2, symbol_order=1)

void plane (unsigned char * d, int ls, int w, int h)
{
  int x;
  int y;
  int i;

  i = 0;
  goto <D.4500>;
  <D.4499>:
  y = 0;
  goto <D.4498>;
  <D.4497>:
  x = 0;
  goto <D.4496>;
  <D.4495>:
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
  <D.4496>:
  if (x < w) goto <D.4495>; else goto <D.4493>;
  <D.4493>:
  y = y + 1;
  <D.4498>:
  if (y < h) goto <D.4497>; else goto <D.4491>;
  <D.4491>:
  sink (d);
  i = i + 1;
  <D.4500>:
  if (i <= 49) goto <D.4499>; else goto <D.4489>;
  <D.4489>:
  return;
}



;; Function cols (cols, funcdef_no=2, decl_uid=4504, cgraph_uid=3, symbol_order=2)

long int cols (const long int * m, long int n, long int stride)
{
  long int r;
  long int c;
  long int t;
  long int D.4518;

  t = 0;
  c = 0;
  goto <D.4516>;
  <D.4515>:
  r = 0;
  goto <D.4514>;
  <D.4513>:
  _1 = r * stride;
  _2 = c + _1;
  _3 = (long unsigned int) _2;
  _4 = _3 * 8;
  _5 = m + _4;
  _6 = *_5;
  t = t + _6;
  r = r + 1;
  <D.4514>:
  if (r <= 7) goto <D.4513>; else goto <D.4511>;
  <D.4511>:
  c = c + 1;
  <D.4516>:
  if (c < n) goto <D.4515>; else goto <D.4509>;
  <D.4509>:
  D.4518 = t;
  goto <D.4519>;
  <D.4519>:
  return D.4518;
}


