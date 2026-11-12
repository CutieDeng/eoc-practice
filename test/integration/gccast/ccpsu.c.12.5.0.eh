
;; Function ea (ea, funcdef_no=0, decl_uid=3606, cgraph_uid=1, symbol_order=0)

unsigned int ea (unsigned int a, int f)
{
  unsigned int t;
  unsigned int c;
  unsigned int D.3640;

  c = 5;
  if (f != 0) goto <D.3638>; else goto <D.3639>;
  <D.3638>:
  c = 5;
  <D.3639>:
  t = -a;
  D.3640 = t * c;
  goto <D.3641>;
  <D.3641>:
  return D.3640;
}



;; Function eb (eb, funcdef_no=1, decl_uid=3612, cgraph_uid=2, symbol_order=1)

unsigned int eb (unsigned int a, int f)
{
  unsigned int t;
  unsigned int c;
  unsigned int D.3644;

  c = 5;
  if (f != 0) goto <D.3642>; else goto <D.3643>;
  <D.3642>:
  c = 5;
  <D.3643>:
  t = -a;
  _1 = c + 1;
  D.3644 = t * _1;
  goto <D.3645>;
  <D.3645>:
  return D.3644;
}



;; Function ec (ec, funcdef_no=2, decl_uid=3618, cgraph_uid=3, symbol_order=2)

unsigned int ec (unsigned int a, int f)
{
  unsigned int t;
  unsigned int c;
  unsigned int D.3648;

  c = 5;
  if (f != 0) goto <D.3646>; else goto <D.3647>;
  <D.3646>:
  c = 5;
  <D.3647>:
  t = -a;
  D.3648 = c + t;
  goto <D.3649>;
  <D.3649>:
  return D.3648;
}



;; Function ed (ed, funcdef_no=3, decl_uid=3625, cgraph_uid=4, symbol_order=3)

void ed (unsigned int a, int f, unsigned int * p)
{
  unsigned int t;
  unsigned int c;
  unsigned int z;

  z = 0;
  c = 5;
  if (f != 0) goto <D.3650>; else goto <D.3651>;
  <D.3650>:
  z = 0;
  c = 5;
  <D.3651>:
  t = -a;
  _1 = t * z;
  *p = _1;
  _2 = p + 4;
  _3 = t * c;
  *_2 = _3;
  return;
}



;; Function eb2 (eb2, funcdef_no=4, decl_uid=3633, cgraph_uid=5, symbol_order=4)

unsigned int eb2 (unsigned int a, int f, unsigned int * p)
{
  unsigned int t;
  unsigned int c;
  unsigned int D.3654;

  c = 5;
  if (f != 0) goto <D.3652>; else goto <D.3653>;
  <D.3652>:
  c = 5;
  <D.3653>:
  t = -a;
  *p = t;
  D.3654 = t * c;
  goto <D.3655>;
  <D.3655>:
  return D.3654;
}


