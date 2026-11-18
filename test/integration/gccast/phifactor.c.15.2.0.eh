
;; Function f1 (f1, funcdef_no=0, decl_uid=4462, cgraph_uid=1, symbol_order=0)

int f1 (unsigned int a)
{
  int r;
  int D.4513;

  r = (int) a;
  if (a > 1) goto <D.4511>; else goto <D.4512>;
  <D.4511>:
  r = 0;
  <D.4512>:
  D.4513 = r;
  goto <D.4514>;
  <D.4514>:
  return D.4513;
}



;; Function f2 (f2, funcdef_no=1, decl_uid=4468, cgraph_uid=2, symbol_order=1)

long int f2 (int c, int a, int b)
{
  long int r;
  long int D.4518;

  if (c != 0) goto <D.4515>; else goto <D.4516>;
  <D.4515>:
  r = (long int) a;
  goto <D.4517>;
  <D.4516>:
  r = (long int) b;
  <D.4517>:
  D.4518 = r;
  goto <D.4519>;
  <D.4519>:
  return D.4518;
}



;; Function f3 (f3, funcdef_no=2, decl_uid=4474, cgraph_uid=3, symbol_order=2)

long int f3 (int c, int a, long int b)
{
  long int r;
  long int D.4522;

  r = b;
  if (c != 0) goto <D.4520>; else goto <D.4521>;
  <D.4520>:
  r = (long int) a;
  <D.4521>:
  D.4522 = r;
  goto <D.4523>;
  <D.4523>:
  return D.4522;
}



;; Function f4 (f4, funcdef_no=3, decl_uid=4478, cgraph_uid=4, symbol_order=3)

long int f4 (int a)
{
  long int r;
  long int D.4526;

  r = 5;
  if (a <= 4) goto <D.4524>; else goto <D.4525>;
  <D.4524>:
  r = (long int) a;
  <D.4525>:
  D.4526 = r;
  goto <D.4527>;
  <D.4527>:
  return D.4526;
}



;; Function f5 (f5, funcdef_no=4, decl_uid=4484, cgraph_uid=5, symbol_order=4)

int f5 (int c, int a, int b)
{
  int r;
  int D.4531;

  if (c != 0) goto <D.4528>; else goto <D.4529>;
  <D.4528>:
  r = -a;
  goto <D.4530>;
  <D.4529>:
  r = -b;
  <D.4530>:
  D.4531 = r;
  goto <D.4532>;
  <D.4532>:
  return D.4531;
}



;; Function f6 (f6, funcdef_no=5, decl_uid=4490, cgraph_uid=6, symbol_order=5)

int f6 (int c, int a, int b)
{
  int r;
  int D.4535;

  r = -b;
  if (c != 0) goto <D.4533>; else goto <D.4534>;
  <D.4533>:
  r = -a;
  <D.4534>:
  D.4535 = r;
  goto <D.4536>;
  <D.4536>:
  return D.4535;
}



;; Function f7 (f7, funcdef_no=6, decl_uid=4495, cgraph_uid=7, symbol_order=6)

int f7 (_Bool c, _Bool x)
{
  int r;
  int D.4539;

  r = 0;
  if (c != 0) goto <D.4537>; else goto <D.4538>;
  <D.4537>:
  r = (int) x;
  <D.4538>:
  D.4539 = r;
  goto <D.4540>;
  <D.4540>:
  return D.4539;
}



;; Function f8 (f8, funcdef_no=7, decl_uid=4500, cgraph_uid=8, symbol_order=7)

unsigned int f8 (unsigned char a, int c)
{
  unsigned int r;
  unsigned int D.4543;

  r = 300;
  if (c != 0) goto <D.4541>; else goto <D.4542>;
  <D.4541>:
  r = (unsigned int) a;
  <D.4542>:
  D.4543 = r;
  goto <D.4544>;
  <D.4544>:
  return D.4543;
}



;; Function f9 (f9, funcdef_no=8, decl_uid=4506, cgraph_uid=9, symbol_order=8)

long int f9 (int c, int a, int b)
{
  int t;
  long int r;
  long int D.4547;

  r = 0;
  if (c != 0) goto <D.4545>; else goto <D.4546>;
  <D.4545>:
  t = a * b;
  r = (long int) t;
  <D.4546>:
  D.4547 = r;
  goto <D.4548>;
  <D.4548>:
  return D.4547;
}


