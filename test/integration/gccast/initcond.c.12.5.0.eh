
;; Function copy_bounded (copy_bounded, funcdef_no=0, decl_uid=3609, cgraph_uid=1, symbol_order=0)

long unsigned int copy_bounded (char * dst, const char * src, long unsigned int size)
{
  const char * q;
  char * p;
  long unsigned int n;
  long unsigned int D.3651;

  if (size == 0) goto <D.3648>; else goto <D.3649>;
  <D.3648>:
  trap ();
  <D.3649>:
  p = dst;
  q = src;
  n = 0;
  goto <D.3617>;
  <D.3616>:
  _1 = *q;
  *p = _1;
  n = n + 1;
  p = p + 1;
  q = q + 1;
  <D.3617>:
  _2 = *q;
  if (_2 != 0) goto <D.3650>; else goto <D.3614>;
  <D.3650>:
  _3 = size + 18446744073709551615;
  if (n < _3) goto <D.3616>; else goto <D.3614>;
  <D.3614>:
  _4 = dst + n;
  *_4 = 0;
  goto <D.3619>;
  <D.3620>:
  n = n + 1;
  <D.3619>:
  q.0_5 = q;
  q = q.0_5 + 1;
  _6 = *q.0_5;
  if (_6 != 0) goto <D.3620>; else goto <D.3618>;
  <D.3618>:
  D.3651 = n;
  goto <D.3652>;
  <D.3652>:
  return D.3651;
}



;; Function above_min (above_min, funcdef_no=1, decl_uid=3622, cgraph_uid=2, symbol_order=1)

int above_min (unsigned int x)
{
  int iftmp.1;
  int D.3653;

  if (x != 0) goto <D.3655>; else goto <D.3656>;
  <D.3655>:
  iftmp.1 = 3;
  goto <D.3657>;
  <D.3656>:
  iftmp.1 = 5;
  <D.3657>:
  D.3653 = iftmp.1;
  goto <D.3658>;
  <D.3658>:
  return D.3653;
}



;; Function below_max (below_max, funcdef_no=2, decl_uid=3626, cgraph_uid=3, symbol_order=2)

int below_max (unsigned char c, int k)
{
  int D.3661;

  if (c != 255) goto <D.3659>; else goto <D.3660>;
  <D.3659>:
  D.3661 = k + 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3662>;
  <D.3660>:
  D.3661 = k;
  goto <D.3662>;
  <D.3662>:
  return D.3661;
}



;; Function guarded (guarded, funcdef_no=3, decl_uid=3630, cgraph_uid=4, symbol_order=3)

int guarded (int * a, int m)
{
  int i;
  int s;
  int D.3665;

  s = 0;
  if (m > 2) goto <D.3663>; else goto <D.3664>;
  <D.3663>:
  i = 2;
  goto <D.3637>;
  <D.3636>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = a + _2;
  _4 = *_3;
  s = s + _4;
  i = i + 1;
  <D.3637>:
  if (i < m) goto <D.3636>; else goto <D.3634>;
  <D.3634>:
  <D.3664>:
  D.3665 = s;
  goto <D.3666>;
  <D.3666>:
  return D.3665;
}



;; Function zero_tail (zero_tail, funcdef_no=4, decl_uid=3640, cgraph_uid=5, symbol_order=4)

void zero_tail (char * a, long unsigned int m)
{
  long unsigned int i;

  if (m > 5) goto <D.3667>; else goto <D.3668>;
  <D.3667>:
  *a = 1;
  i = 6;
  goto <D.3646>;
  <D.3645>:
  _1 = a + i;
  *_1 = 0;
  i = i + 1;
  <D.3646>:
  if (i < m) goto <D.3645>; else goto <D.3643>;
  <D.3643>:
  <D.3668>:
  return;
}


