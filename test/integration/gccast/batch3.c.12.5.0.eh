
;; Function h1 (h1, funcdef_no=0, decl_uid=3605, cgraph_uid=1, symbol_order=0)

unsigned int h1 (unsigned int x)
{
  unsigned int y;
  unsigned int D.3636;

  y = x / 3;
  D.3636 = y / 5;
  goto <D.3637>;
  <D.3637>:
  return D.3636;
}



;; Function h2 (h2, funcdef_no=1, decl_uid=3609, cgraph_uid=2, symbol_order=1)

unsigned int h2 (unsigned int x)
{
  unsigned int z;
  unsigned int y;
  unsigned int D.3638;

  y = x / 3;
  z = y % 5;
  _1 = y / 5;
  D.3638 = z + _1;
  goto <D.3639>;
  <D.3639>:
  return D.3638;
}



;; Function h3 (h3, funcdef_no=2, decl_uid=3615, cgraph_uid=3, symbol_order=2)

long int h3 (int * p, int * q)
{
  long int D.3640;

  D.3640 = q - p;
  goto <D.3641>;
  <D.3641>:
  return D.3640;
}



;; Function h4 (h4, funcdef_no=3, decl_uid=3618, cgraph_uid=4, symbol_order=3)

int h4 (int a)
{
  int D.3642;

  D.3642 = MIN_EXPR <a, 5>;
  goto <D.3643>;
  <D.3643>:
  return D.3642;
}



;; Function h5 (h5, funcdef_no=4, decl_uid=3621, cgraph_uid=5, symbol_order=4)

int h5 (int a)
{
  int D.3644;

  D.3644 = MIN_EXPR <a, 6>;
  goto <D.3645>;
  <D.3645>:
  return D.3644;
}



;; Function h6 (h6, funcdef_no=5, decl_uid=3624, cgraph_uid=6, symbol_order=5)

unsigned int h6 (unsigned int x)
{
  unsigned int y;
  unsigned int D.3646;

  y = x * 8;
  D.3646 = y / 4;
  goto <D.3647>;
  <D.3647>:
  return D.3646;
}



;; Function h7 (h7, funcdef_no=6, decl_uid=3628, cgraph_uid=7, symbol_order=6)

int h7 (int a)
{
  int iftmp.0;
  int D.3648;

  if (a != 0) goto <D.3650>; else goto <D.3651>;
  <D.3650>:
  iftmp.0 = a;
  goto <D.3652>;
  <D.3651>:
  iftmp.0 = 1;
  <D.3652>:
  D.3648 = iftmp.0;
  goto <D.3653>;
  <D.3653>:
  return D.3648;
}



;; Function h8 (h8, funcdef_no=7, decl_uid=3632, cgraph_uid=8, symbol_order=7)

long int h8 (long int * p, long int * q)
{
  long int d;
  long int D.3654;

  _1 = q - p;
  d = _1 /[ex] 8;
  D.3654 = d * 3;
  goto <D.3655>;
  <D.3655>:
  return D.3654;
}


