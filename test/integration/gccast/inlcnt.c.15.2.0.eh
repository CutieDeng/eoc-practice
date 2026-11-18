
;; Function count_pos (count_pos, funcdef_no=0, decl_uid=4463, cgraph_uid=1, symbol_order=0)

int count_pos (const int * p, int n)
{
  int i;
  int c;
  int D.4501;

  c = 0;
  i = 0;
  goto <D.4470>;
  <D.4469>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = p + _2;
  _4 = *_3;
  if (_4 > 0) goto <D.4499>; else goto <D.4500>;
  <D.4499>:
  c = c + 1;
  <D.4500>:
  i = i + 1;
  <D.4470>:
  if (i < n) goto <D.4469>; else goto <D.4467>;
  <D.4467>:
  D.4501 = c;
  goto <D.4502>;
  <D.4502>:
  return D.4501;
}



;; Function scan (scan, funcdef_no=1, decl_uid=4474, cgraph_uid=2, symbol_order=1)

int scan (const int * p, int n, int lim)
{
  int i;
  int c;
  int D.4505;

  c = 0;
  i = 0;
  goto <D.4481>;
  <D.4480>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = p + _2;
  _4 = *_3;
  if (lim < _4) goto <D.4503>; else goto <D.4504>;
  <D.4503>:
  goto <D.4478>;
  <D.4504>:
  _5 = (long unsigned int) i;
  _6 = _5 * 4;
  _7 = p + _6;
  _8 = *_7;
  c = c + _8;
  i = i + 1;
  <D.4481>:
  if (i < n) goto <D.4480>; else goto <D.4478>;
  <D.4478>:
  D.4505 = c;
  goto <D.4506>;
  <D.4506>:
  return D.4505;
}



;; Function once_in_branch (once_in_branch, funcdef_no=2, decl_uid=4485, cgraph_uid=3, symbol_order=2)

int once_in_branch (const int * p, int n, int k)
{
  int D.4509;

  if (k > 3) goto <D.4507>; else goto <D.4508>;
  <D.4507>:
  _1 = count_pos (p, n);
  D.4509 = k + _1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4510>;
  <D.4508>:
  D.4509 = k;
  goto <D.4510>;
  <D.4510>:
  return D.4509;
}



;; Function once_in_loop (once_in_loop, funcdef_no=3, decl_uid=4490, cgraph_uid=4, symbol_order=3)

int once_in_loop (const int * p, int n, int m)
{
  int j;
  int t;
  int D.4514;
  int D.4513;

  t = 0;
  j = 0;
  goto <D.4497>;
  <D.4496>:
  _1 = (long unsigned int) j;
  _2 = _1 * 4;
  _3 = p + _2;
  _4 = *_3;
  if (_4 != 0) goto <D.4511>; else goto <D.4512>;
  <D.4511>:
  D.4513 = scan (p, n, j);
  t = D.4513 + t;
  <D.4512>:
  j = j + 1;
  <D.4497>:
  if (j < m) goto <D.4496>; else goto <D.4494>;
  <D.4494>:
  D.4514 = t;
  goto <D.4515>;
  <D.4515>:
  return D.4514;
}


