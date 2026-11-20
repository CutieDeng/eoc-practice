
;; Function best (best, funcdef_no=3, decl_uid=4628, cgraph_uid=4, symbol_order=3)

int best (const int * p)
{
  int b;
  int D.4668;

  b = 0;
  if (p == 0B) goto <D.4666>; else goto <D.4667>;
  <D.4666>:
  D.4668 = 44100;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4672>;
  <D.4667>:
  goto <D.4632>;
  <D.4633>:
  if (b == 0) goto <D.4669>; else goto <D.4671>;
  <D.4671>:
  _1 = *p;
  _2 = 44100 - _1;
  _3 = ABS_EXPR <_2>;
  _4 = 44100 - b;
  _5 = ABS_EXPR <_4>;
  if (_3 < _5) goto <D.4669>; else goto <D.4670>;
  <D.4669>:
  b = *p;
  <D.4670>:
  p = p + 4;
  <D.4632>:
  _6 = *p;
  if (_6 != 0) goto <D.4633>; else goto <D.4631>;
  <D.4631>:
  D.4668 = b;
  goto <D.4672>;
  <D.4672>:
  return D.4668;
}



;; Function first_flag (first_flag, funcdef_no=4, decl_uid=4635, cgraph_uid=5, symbol_order=4)

void first_flag (int n)
{
  int i;
  int first;

  first = 1;
  i = 0;
  goto <D.4642>;
  <D.4641>:
  if (first != 0) goto <D.4673>; else goto <D.4674>;
  <D.4673>:
  init ();
  <D.4674>:
  first = 0;
  body (i);
  i = i + 1;
  <D.4642>:
  if (i < n) goto <D.4641>; else goto <D.4639>;
  <D.4639>:
  return;
}



;; Function drain (drain, funcdef_no=5, decl_uid=4644, cgraph_uid=6, symbol_order=5)

int drain (int * s)
{
  int ret;
  int D.4679;

  ret = 0;
  goto <D.4648>;
  <D.4649>:
  ret = recv (s);
  if (ret == -35) goto <D.4647>; else goto <D.4675>;
  <D.4675>:
  if (ret == -541478725) goto <D.4647>; else goto <D.4676>;
  <D.4676>:
  if (ret < 0) goto <D.4677>; else goto <D.4678>;
  <D.4677>:
  D.4679 = ret;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4680>;
  <D.4678>:
  emit (ret);
  <D.4648>:
  if (ret >= 0) goto <D.4649>; else goto <D.4647>;
  <D.4647>:
  _1 = ret == -541478725;
  D.4679 = (int) _1;
  goto <D.4680>;
  <D.4680>:
  return D.4679;
}



;; Function nested (nested, funcdef_no=6, decl_uid=4652, cgraph_uid=7, symbol_order=6)

int nested (const int * * rows, int n)
{
  int b;
  const int * p;
  int i;
  int t;
  int D.4684;

  t = 0;
  i = 0;
  goto <D.4664>;
  <D.4663>:
  _1 = (long unsigned int) i;
  _2 = _1 * 8;
  _3 = rows + _2;
  p = *_3;
  b = 0;
  goto <D.4661>;
  <D.4662>:
  if (b == 0) goto <D.4681>; else goto <D.4683>;
  <D.4683>:
  _4 = *p;
  if (b > _4) goto <D.4681>; else goto <D.4682>;
  <D.4681>:
  b = *p;
  <D.4682>:
  p = p + 4;
  <D.4661>:
  _5 = *p;
  if (_5 != 0) goto <D.4662>; else goto <D.4660>;
  <D.4660>:
  t = t + b;
  i = i + 1;
  <D.4664>:
  if (i < n) goto <D.4663>; else goto <D.4658>;
  <D.4658>:
  D.4684 = t;
  goto <D.4685>;
  <D.4685>:
  return D.4684;
}


