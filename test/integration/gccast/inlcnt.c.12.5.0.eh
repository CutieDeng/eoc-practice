
;; Function count_pos (count_pos, funcdef_no=0, decl_uid=3606, cgraph_uid=1, symbol_order=0)

int count_pos (const int * p, int n)
{
  int i;
  int c;
  int D.3644;

  c = 0;
  i = 0;
  goto <D.3613>;
  <D.3612>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = p + _2;
  _4 = *_3;
  if (_4 > 0) goto <D.3642>; else goto <D.3643>;
  <D.3642>:
  c = c + 1;
  <D.3643>:
  i = i + 1;
  <D.3613>:
  if (i < n) goto <D.3612>; else goto <D.3610>;
  <D.3610>:
  D.3644 = c;
  goto <D.3645>;
  <D.3645>:
  return D.3644;
}



;; Function scan (scan, funcdef_no=1, decl_uid=3617, cgraph_uid=2, symbol_order=1)

int scan (const int * p, int n, int lim)
{
  int i;
  int c;
  int D.3648;

  c = 0;
  i = 0;
  goto <D.3624>;
  <D.3623>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = p + _2;
  _4 = *_3;
  if (lim < _4) goto <D.3646>; else goto <D.3647>;
  <D.3646>:
  goto <D.3621>;
  <D.3647>:
  _5 = (long unsigned int) i;
  _6 = _5 * 4;
  _7 = p + _6;
  _8 = *_7;
  c = c + _8;
  i = i + 1;
  <D.3624>:
  if (i < n) goto <D.3623>; else goto <D.3621>;
  <D.3621>:
  D.3648 = c;
  goto <D.3649>;
  <D.3649>:
  return D.3648;
}



;; Function once_in_branch (once_in_branch, funcdef_no=2, decl_uid=3628, cgraph_uid=3, symbol_order=2)

int once_in_branch (const int * p, int n, int k)
{
  int D.3652;

  if (k > 3) goto <D.3650>; else goto <D.3651>;
  <D.3650>:
  _1 = count_pos (p, n);
  D.3652 = k + _1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3653>;
  <D.3651>:
  D.3652 = k;
  goto <D.3653>;
  <D.3653>:
  return D.3652;
}



;; Function once_in_loop (once_in_loop, funcdef_no=3, decl_uid=3633, cgraph_uid=4, symbol_order=3)

int once_in_loop (const int * p, int n, int m)
{
  int j;
  int t;
  int D.3657;
  int D.3656;

  t = 0;
  j = 0;
  goto <D.3640>;
  <D.3639>:
  _1 = (long unsigned int) j;
  _2 = _1 * 4;
  _3 = p + _2;
  _4 = *_3;
  if (_4 != 0) goto <D.3654>; else goto <D.3655>;
  <D.3654>:
  D.3656 = scan (p, n, j);
  t = D.3656 + t;
  <D.3655>:
  j = j + 1;
  <D.3640>:
  if (j < m) goto <D.3639>; else goto <D.3637>;
  <D.3637>:
  D.3657 = t;
  goto <D.3658>;
  <D.3658>:
  return D.3657;
}


