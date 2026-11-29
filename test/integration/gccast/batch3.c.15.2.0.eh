
;; Function h1 (h1, funcdef_no=0, decl_uid=4462, cgraph_uid=1, symbol_order=0)

unsigned int h1 (unsigned int x)
{
  unsigned int y;
  unsigned int D.4493;

  y = x / 3;
  D.4493 = y / 5;
  goto <D.4494>;
  <D.4494>:
  return D.4493;
}



;; Function h2 (h2, funcdef_no=1, decl_uid=4466, cgraph_uid=2, symbol_order=1)

unsigned int h2 (unsigned int x)
{
  unsigned int z;
  unsigned int y;
  unsigned int D.4495;

  y = x / 3;
  z = y % 5;
  _1 = y / 5;
  D.4495 = z + _1;
  goto <D.4496>;
  <D.4496>:
  return D.4495;
}



;; Function h3 (h3, funcdef_no=2, decl_uid=4472, cgraph_uid=3, symbol_order=2)

long int h3 (int * p, int * q)
{
  long int D.4497;

  D.4497 = q - p;
  goto <D.4498>;
  <D.4498>:
  return D.4497;
}



;; Function h4 (h4, funcdef_no=3, decl_uid=4475, cgraph_uid=4, symbol_order=3)

int h4 (int a)
{
  int D.4499;

  D.4499 = MIN_EXPR <a, 5>;
  goto <D.4500>;
  <D.4500>:
  return D.4499;
}



;; Function h5 (h5, funcdef_no=4, decl_uid=4478, cgraph_uid=5, symbol_order=4)

int h5 (int a)
{
  int D.4501;

  D.4501 = MIN_EXPR <a, 6>;
  goto <D.4502>;
  <D.4502>:
  return D.4501;
}



;; Function h6 (h6, funcdef_no=5, decl_uid=4481, cgraph_uid=6, symbol_order=5)

unsigned int h6 (unsigned int x)
{
  unsigned int y;
  unsigned int D.4503;

  y = x * 8;
  D.4503 = y >> 2;
  goto <D.4504>;
  <D.4504>:
  return D.4503;
}



;; Function h7 (h7, funcdef_no=6, decl_uid=4485, cgraph_uid=7, symbol_order=6)

int h7 (int a)
{
  int D.4505;

  if (a != 0) goto <D.4506>; else goto <D.4507>;
  <D.4506>:
  D.4505 = a;
  goto <D.4508>;
  <D.4507>:
  D.4505 = 1;
  <D.4508>:
  goto <D.4509>;
  <D.4509>:
  return D.4505;
}



;; Function h8 (h8, funcdef_no=7, decl_uid=4489, cgraph_uid=8, symbol_order=7)

long int h8 (long int * p, long int * q)
{
  long int d;
  long int D.4510;

  _1 = q - p;
  d = _1 /[ex] 8;
  D.4510 = d * 3;
  goto <D.4511>;
  <D.4511>:
  return D.4510;
}


