
;; Function hi (hi, funcdef_no=0, decl_uid=3608, cgraph_uid=1, symbol_order=0)

void hi (const short unsigned int * p, int n)
{
  int i;

  i = 0;
  goto <D.3614>;
  <D.3613>:
  _1 = (long unsigned int) i;
  _2 = _1 * 2;
  _3 = p + _2;
  _4 = *_3;
  _5 = _4 >> 8;
  _6 = (int) _5;
  _7 = _6 & 255;
  use (_7);
  i = i + 1;
  <D.3614>:
  if (i < n) goto <D.3613>; else goto <D.3611>;
  <D.3611>:
  return;
}



;; Function lo (lo, funcdef_no=1, decl_uid=3616, cgraph_uid=2, symbol_order=1)

unsigned int lo (unsigned int x)
{
  unsigned int t;
  unsigned int D.3633;

  t = x << 8;
  D.3633 = t & 65280;
  goto <D.3634>;
  <D.3634>:
  return D.3633;
}



;; Function gone (gone, funcdef_no=2, decl_uid=3620, cgraph_uid=3, symbol_order=2)

unsigned int gone (unsigned int x)
{
  unsigned int t;
  unsigned int D.3635;

  t = x << 16;
  D.3635 = t & 65280;
  goto <D.3636>;
  <D.3636>:
  return D.3635;
}



;; Function top (top, funcdef_no=3, decl_uid=3624, cgraph_uid=4, symbol_order=3)

int top (int x)
{
  int t;
  int D.3637;

  t = x >> 24;
  D.3637 = t & 255;
  goto <D.3638>;
  <D.3638>:
  return D.3637;
}



;; Function nib (nib, funcdef_no=4, decl_uid=3628, cgraph_uid=5, symbol_order=4)

int nib (unsigned char c)
{
  int t;
  int w;
  int D.3639;

  w = (int) c;
  t = w >> 4;
  D.3639 = t & 15;
  goto <D.3640>;
  <D.3640>:
  return D.3639;
}


