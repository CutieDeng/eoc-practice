
;; Function copy_bounded (copy_bounded, funcdef_no=0, decl_uid=4466, cgraph_uid=1, symbol_order=0)

long unsigned int copy_bounded (char * dst, const char * src, long unsigned int size)
{
  const char * q;
  char * p;
  long unsigned int n;
  long unsigned int D.4508;

  if (size == 0) goto <D.4505>; else goto <D.4506>;
  <D.4505>:
  trap ();
  <D.4506>:
  p = dst;
  q = src;
  n = 0;
  goto <D.4474>;
  <D.4473>:
  _1 = *q;
  *p = _1;
  n = n + 1;
  p = p + 1;
  q = q + 1;
  <D.4474>:
  _2 = *q;
  if (_2 != 0) goto <D.4507>; else goto <D.4471>;
  <D.4507>:
  _3 = size + 18446744073709551615;
  if (n < _3) goto <D.4473>; else goto <D.4471>;
  <D.4471>:
  _4 = dst + n;
  *_4 = 0;
  goto <D.4476>;
  <D.4477>:
  n = n + 1;
  <D.4476>:
  q.0_5 = q;
  q = q.0_5 + 1;
  _6 = *q.0_5;
  if (_6 != 0) goto <D.4477>; else goto <D.4475>;
  <D.4475>:
  D.4508 = n;
  goto <D.4509>;
  <D.4509>:
  return D.4508;
}



;; Function above_min (above_min, funcdef_no=1, decl_uid=4479, cgraph_uid=2, symbol_order=1)

int above_min (unsigned int x)
{
  int D.4510;

  if (x != 0) goto <D.4511>; else goto <D.4512>;
  <D.4511>:
  D.4510 = 3;
  goto <D.4513>;
  <D.4512>:
  D.4510 = 5;
  <D.4513>:
  goto <D.4514>;
  <D.4514>:
  return D.4510;
}



;; Function below_max (below_max, funcdef_no=2, decl_uid=4483, cgraph_uid=3, symbol_order=2)

int below_max (unsigned char c, int k)
{
  int D.4517;

  if (c != 255) goto <D.4515>; else goto <D.4516>;
  <D.4515>:
  D.4517 = k + 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4518>;
  <D.4516>:
  D.4517 = k;
  goto <D.4518>;
  <D.4518>:
  return D.4517;
}



;; Function guarded (guarded, funcdef_no=3, decl_uid=4487, cgraph_uid=4, symbol_order=3)

int guarded (int * a, int m)
{
  int i;
  int s;
  int D.4521;

  s = 0;
  if (m > 2) goto <D.4519>; else goto <D.4520>;
  <D.4519>:
  i = 2;
  goto <D.4494>;
  <D.4493>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = a + _2;
  _4 = *_3;
  s = s + _4;
  i = i + 1;
  <D.4494>:
  if (i < m) goto <D.4493>; else goto <D.4491>;
  <D.4491>:
  <D.4520>:
  D.4521 = s;
  goto <D.4522>;
  <D.4522>:
  return D.4521;
}



;; Function zero_tail (zero_tail, funcdef_no=4, decl_uid=4497, cgraph_uid=5, symbol_order=4)

void zero_tail (char * a, long unsigned int m)
{
  long unsigned int i;

  if (m > 5) goto <D.4523>; else goto <D.4524>;
  <D.4523>:
  *a = 1;
  i = 6;
  goto <D.4503>;
  <D.4502>:
  _1 = a + i;
  *_1 = 0;
  i = i + 1;
  <D.4503>:
  if (i < m) goto <D.4502>; else goto <D.4500>;
  <D.4500>:
  <D.4524>:
  return;
}


