
;; Function ea (ea, funcdef_no=0, decl_uid=4463, cgraph_uid=1, symbol_order=0)

unsigned int ea (unsigned int a, int f)
{
  unsigned int t;
  unsigned int c;
  unsigned int D.4497;

  c = 5;
  if (f != 0) goto <D.4495>; else goto <D.4496>;
  <D.4495>:
  c = 5;
  <D.4496>:
  t = -a;
  D.4497 = t * c;
  goto <D.4498>;
  <D.4498>:
  return D.4497;
}



;; Function eb (eb, funcdef_no=1, decl_uid=4469, cgraph_uid=2, symbol_order=1)

unsigned int eb (unsigned int a, int f)
{
  unsigned int t;
  unsigned int c;
  unsigned int D.4501;

  c = 5;
  if (f != 0) goto <D.4499>; else goto <D.4500>;
  <D.4499>:
  c = 5;
  <D.4500>:
  t = -a;
  _1 = c + 1;
  D.4501 = t * _1;
  goto <D.4502>;
  <D.4502>:
  return D.4501;
}



;; Function ec (ec, funcdef_no=2, decl_uid=4475, cgraph_uid=3, symbol_order=2)

unsigned int ec (unsigned int a, int f)
{
  unsigned int t;
  unsigned int c;
  unsigned int D.4505;

  c = 5;
  if (f != 0) goto <D.4503>; else goto <D.4504>;
  <D.4503>:
  c = 5;
  <D.4504>:
  t = -a;
  D.4505 = c + t;
  goto <D.4506>;
  <D.4506>:
  return D.4505;
}



;; Function ed (ed, funcdef_no=3, decl_uid=4482, cgraph_uid=4, symbol_order=3)

void ed (unsigned int a, int f, unsigned int * p)
{
  unsigned int t;
  unsigned int c;
  unsigned int z;

  z = 0;
  c = 5;
  if (f != 0) goto <D.4507>; else goto <D.4508>;
  <D.4507>:
  z = 0;
  c = 5;
  <D.4508>:
  t = -a;
  _1 = t * z;
  *p = _1;
  _2 = p + 4;
  _3 = t * c;
  *_2 = _3;
  return;
}



;; Function eb2 (eb2, funcdef_no=4, decl_uid=4490, cgraph_uid=5, symbol_order=4)

unsigned int eb2 (unsigned int a, int f, unsigned int * p)
{
  unsigned int t;
  unsigned int c;
  unsigned int D.4511;

  c = 5;
  if (f != 0) goto <D.4509>; else goto <D.4510>;
  <D.4509>:
  c = 5;
  <D.4510>:
  t = -a;
  *p = t;
  D.4511 = t * c;
  goto <D.4512>;
  <D.4512>:
  return D.4511;
}


