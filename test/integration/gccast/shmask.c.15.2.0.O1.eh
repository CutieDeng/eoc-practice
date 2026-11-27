
;; Function hi (hi, funcdef_no=0, decl_uid=4465, cgraph_uid=1, symbol_order=0)

void hi (const short unsigned int * p, int n)
{
  int i;

  i = 0;
  goto <D.4471>;
  <D.4470>:
  _1 = (long unsigned int) i;
  _2 = _1 * 2;
  _3 = p + _2;
  _4 = *_3;
  _5 = _4 >> 8;
  _6 = (int) _5;
  _7 = _6 & 255;
  use (_7);
  i = i + 1;
  <D.4471>:
  if (i < n) goto <D.4470>; else goto <D.4468>;
  <D.4468>:
  return;
}



;; Function lo (lo, funcdef_no=1, decl_uid=4473, cgraph_uid=2, symbol_order=1)

unsigned int lo (unsigned int x)
{
  unsigned int t;
  unsigned int D.4490;

  t = x << 8;
  D.4490 = t & 65280;
  goto <D.4491>;
  <D.4491>:
  return D.4490;
}



;; Function gone (gone, funcdef_no=2, decl_uid=4477, cgraph_uid=3, symbol_order=2)

unsigned int gone (unsigned int x)
{
  unsigned int t;
  unsigned int D.4492;

  t = x << 16;
  D.4492 = t & 65280;
  goto <D.4493>;
  <D.4493>:
  return D.4492;
}



;; Function top (top, funcdef_no=3, decl_uid=4481, cgraph_uid=4, symbol_order=3)

int top (int x)
{
  int t;
  int D.4494;

  t = x >> 24;
  D.4494 = t & 255;
  goto <D.4495>;
  <D.4495>:
  return D.4494;
}



;; Function nib (nib, funcdef_no=4, decl_uid=4485, cgraph_uid=5, symbol_order=4)

int nib (unsigned char c)
{
  int t;
  int w;
  int D.4496;

  w = (int) c;
  t = w >> 4;
  D.4496 = t & 15;
  goto <D.4497>;
  <D.4497>:
  return D.4496;
}


