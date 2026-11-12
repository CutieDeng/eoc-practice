
;; Function l1 (l1, funcdef_no=0, decl_uid=3608, cgraph_uid=1, symbol_order=0)

void l1 (int * a, int x, int y, int n)
{
  int i;

  i = 0;
  goto <D.3614>;
  <D.3613>:
  _1 = x * y;
  _2 = (long unsigned int) i;
  _3 = _2 * 4;
  _4 = a + _3;
  _5 = i + _1;
  *_4 = _5;
  i = i + 1;
  <D.3614>:
  if (i < n) goto <D.3613>; else goto <D.3611>;
  <D.3611>:
  return;
}



;; Function l2 (l2, funcdef_no=1, decl_uid=3618, cgraph_uid=2, symbol_order=1)

int l2 (int * p, int * q, int n)
{
  int i;
  int s;
  int D.3700;

  s = 0;
  i = 0;
  goto <D.3625>;
  <D.3624>:
  _1 = p != q;
  _2 = (int) _1;
  _3 = i + _2;
  s = s + _3;
  i = i + 1;
  <D.3625>:
  if (i < n) goto <D.3624>; else goto <D.3622>;
  <D.3622>:
  D.3700 = s;
  goto <D.3701>;
  <D.3701>:
  return D.3700;
}



;; Function l3 (l3, funcdef_no=2, decl_uid=3628, cgraph_uid=3, symbol_order=2)

int l3 (int * p, int n)
{
  int i;
  int s;
  int D.3702;

  s = 0;
  i = 0;
  goto <D.3635>;
  <D.3634>:
  _1 = *p;
  _2 = i + _1;
  s = s + _2;
  i = i + 1;
  <D.3635>:
  if (i < n) goto <D.3634>; else goto <D.3632>;
  <D.3632>:
  D.3702 = s;
  goto <D.3703>;
  <D.3703>:
  return D.3702;
}



;; Function l4 (l4, funcdef_no=3, decl_uid=3640, cgraph_uid=4, symbol_order=3)

int l4 (int * c, int x, int y, int n)
{
  int i;
  int s;
  int D.3706;

  s = 0;
  i = 0;
  goto <D.3647>;
  <D.3646>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = c + _2;
  _4 = *_3;
  if (_4 != 0) goto <D.3704>; else goto <D.3705>;
  <D.3704>:
  _5 = x * y;
  s = s + _5;
  <D.3705>:
  i = i + 1;
  <D.3647>:
  if (i < n) goto <D.3646>; else goto <D.3644>;
  <D.3644>:
  D.3706 = s;
  goto <D.3707>;
  <D.3707>:
  return D.3706;
}



;; Function l5 (l5, funcdef_no=4, decl_uid=3652, cgraph_uid=5, symbol_order=4)

void l5 (int * a, int x, int y, int n)
{
  int i;

  i = 0;
  goto <D.3658>;
  <D.3657>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = a + _2;
  _4 = x / y;
  *_3 = _4;
  i = i + 1;
  <D.3658>:
  if (i < n) goto <D.3657>; else goto <D.3655>;
  <D.3655>:
  return;
}



;; Function l6 (l6, funcdef_no=5, decl_uid=3663, cgraph_uid=6, symbol_order=5)

int l6 (int * c, int x, int y, int n)
{
  int i;
  int s;
  int D.3710;

  s = 0;
  i = 0;
  goto <D.3670>;
  <D.3669>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = c + _2;
  _4 = *_3;
  if (_4 != 0) goto <D.3708>; else goto <D.3709>;
  <D.3708>:
  _5 = x / y;
  s = s + _5;
  <D.3709>:
  i = i + 1;
  <D.3670>:
  if (i < n) goto <D.3669>; else goto <D.3667>;
  <D.3667>:
  D.3710 = s;
  goto <D.3711>;
  <D.3711>:
  return D.3710;
}



;; Function l7 (l7, funcdef_no=6, decl_uid=3675, cgraph_uid=7, symbol_order=6)

void l7 (unsigned int * a, unsigned int b, int * q, int n)
{
  int i;

  i = 0;
  goto <D.3681>;
  <D.3680>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = a + _2;
  _4 = *_3;
  _5 = _4 >> b;
  _6 = _5 & 1;
  if (_6 != 0) goto <D.3712>; else goto <D.3713>;
  <D.3712>:
  _7 = (long unsigned int) i;
  _8 = _7 * 4;
  _9 = q + _8;
  *_9 = 0;
  <D.3713>:
  i = i + 1;
  <D.3681>:
  if (i < n) goto <D.3680>; else goto <D.3678>;
  <D.3678>:
  return;
}



;; Function l8 (l8, funcdef_no=7, decl_uid=3686, cgraph_uid=8, symbol_order=7)

void l8 (int * a, int x, int n, int m)
{
  int t;
  int j;
  int i;

  i = 0;
  goto <D.3698>;
  <D.3697>:
  j = 0;
  goto <D.3696>;
  <D.3695>:
  _1 = (long unsigned int) j;
  _2 = _1 * 4;
  _3 = a + _2;
  t = *_3;
  _4 = x * i;
  _5 = (long unsigned int) j;
  _6 = _5 * 4;
  _7 = a + _6;
  _8 = t + _4;
  *_7 = _8;
  j = j + 1;
  <D.3696>:
  if (j < m) goto <D.3695>; else goto <D.3693>;
  <D.3693>:
  i = i + 1;
  <D.3698>:
  if (i < n) goto <D.3697>; else goto <D.3691>;
  <D.3691>:
  return;
}


