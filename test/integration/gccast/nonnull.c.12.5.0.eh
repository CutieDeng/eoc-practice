
;; Function nn_pre (nn_pre, funcdef_no=0, decl_uid=3606, cgraph_uid=1, symbol_order=0)

int nn_pre (int * p, int n)
{
  int i;
  int s;
  int D.3638;

  s = *p;
  i = 0;
  goto <D.3613>;
  <D.3612>:
  if (p != 0B) goto <D.3636>; else goto <D.3637>;
  <D.3636>:
  s = s + i;
  <D.3637>:
  i = i + 1;
  <D.3613>:
  if (i < n) goto <D.3612>; else goto <D.3610>;
  <D.3610>:
  D.3638 = s;
  goto <D.3639>;
  <D.3639>:
  return D.3638;
}



;; Function nn_cast (nn_cast, funcdef_no=1, decl_uid=3616, cgraph_uid=2, symbol_order=1)

long unsigned int nn_cast (int * p, int n)
{
  long unsigned int u;
  int x;
  long unsigned int D.3640;

  x = *p;
  u = (long unsigned int) p;
  _1 = (long unsigned int) x;
  _2 = u + _1;
  _3 = (long unsigned int) n;
  D.3640 = _2 + _3;
  goto <D.3641>;
  <D.3641>:
  return D.3640;
}



;; Function nn_store (nn_store, funcdef_no=2, decl_uid=3622, cgraph_uid=3, symbol_order=2)

int nn_store (int * p, int v)
{
  int D.3642;

  *p = v;
  _1 = p == 0B;
  D.3642 = (int) _1;
  goto <D.3643>;
  <D.3643>:
  return D.3642;
}



;; Function nn_loop (nn_loop, funcdef_no=3, decl_uid=3626, cgraph_uid=4, symbol_order=3)

int nn_loop (int * * pp, int n)
{
  int * p;
  int i;
  int s;
  int D.3646;

  s = 0;
  i = 0;
  goto <D.3634>;
  <D.3633>:
  _1 = (long unsigned int) i;
  _2 = _1 * 8;
  _3 = pp + _2;
  p = *_3;
  _4 = *p;
  s = s + _4;
  if (p != 0B) goto <D.3644>; else goto <D.3645>;
  <D.3644>:
  s = s + 1;
  <D.3645>:
  i = i + 1;
  <D.3634>:
  if (i < n) goto <D.3633>; else goto <D.3631>;
  <D.3631>:
  D.3646 = s;
  goto <D.3647>;
  <D.3647>:
  return D.3646;
}


