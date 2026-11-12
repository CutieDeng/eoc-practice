
;; Function n1 (n1, funcdef_no=0, decl_uid=4464, cgraph_uid=1, symbol_order=0)

unsigned int n1 (unsigned int x, unsigned int * p, unsigned int * q)
{
  unsigned int b;
  unsigned int a;
  unsigned int D.4538;

  a = x * 3;
  b = x * 4294967293;
  *p = a;
  *q = b;
  D.4538 = a + b;
  goto <D.4539>;
  <D.4539>:
  return D.4538;
}



;; Function n2 (n2, funcdef_no=1, decl_uid=4471, cgraph_uid=2, symbol_order=1)

int n2 (int x, int y, int * p)
{
  int b;
  int n;
  int a;
  int D.4540;

  a = x * y;
  n = -x;
  b = n * y;
  *p = a;
  D.4540 = b;
  goto <D.4541>;
  <D.4541>:
  return D.4540;
}



;; Function n3 (n3, funcdef_no=2, decl_uid=4479, cgraph_uid=3, symbol_order=2)

int n3 (int x, int y, int * p)
{
  int b;
  int a;
  int n;
  int D.4542;

  n = -y;
  a = x * n;
  b = x * y;
  *p = a;
  D.4542 = b;
  goto <D.4543>;
  <D.4543>:
  return D.4542;
}



;; Function n4 (n4, funcdef_no=3, decl_uid=4487, cgraph_uid=4, symbol_order=3)

int n4 (int x, int y, int * p)
{
  int b;
  int n;
  int a;
  int D.4544;

  a = x / y;
  n = -x;
  b = n / y;
  *p = a;
  D.4544 = b;
  goto <D.4545>;
  <D.4545>:
  return D.4544;
}



;; Function n5 (n5, funcdef_no=4, decl_uid=4495, cgraph_uid=5, symbol_order=4)

unsigned int n5 (unsigned int x, unsigned int y, unsigned int * p)
{
  unsigned int b;
  unsigned int n;
  unsigned int a;
  unsigned int D.4546;

  a = x / y;
  n = -x;
  b = n / y;
  *p = a;
  D.4546 = b;
  goto <D.4547>;
  <D.4547>:
  return D.4546;
}



;; Function n6 (n6, funcdef_no=5, decl_uid=4503, cgraph_uid=6, symbol_order=5)

int n6 (int x, int * p, int * q)
{
  int b;
  int c;
  int a;
  int D.4548;

  a = x * 3;
  c = -a;
  b = x * -3;
  *p = a;
  *q = c;
  D.4548 = b;
  goto <D.4549>;
  <D.4549>:
  return D.4548;
}



;; Function n7 (n7, funcdef_no=6, decl_uid=4510, cgraph_uid=7, symbol_order=6)

int n7 (int x, int * p)
{
  int b;
  int a;
  int D.4550;

  a = x * 5;
  b = x * -5;
  *p = a;
  D.4550 = b;
  goto <D.4551>;
  <D.4551>:
  return D.4550;
}



;; Function n8 (n8, funcdef_no=7, decl_uid=4519, cgraph_uid=8, symbol_order=7)

int n8 (int s, int c, int x, int * p, int * q)
{
  int a2;
  int a1;
  int b;
  int a;
  int D.4552;

  a = x * 3;
  b = x * -3;
  *p = a;
  *q = b;
  a1 = c * s;
  _1 = c + 1;
  a2 = s * _1;
  *p = a1;
  D.4552 = a2;
  goto <D.4553>;
  <D.4553>:
  return D.4552;
}



;; Function n9 (n9, funcdef_no=8, decl_uid=4530, cgraph_uid=9, symbol_order=8)

unsigned int n9 (unsigned int s, unsigned int c, unsigned int x, unsigned int * p, unsigned int * q)
{
  unsigned int a3;
  unsigned int a2;
  unsigned int a1;
  unsigned int b;
  unsigned int a;
  unsigned int D.4554;

  a = x * 3;
  b = x * 4294967293;
  *p = a;
  *q = b;
  a1 = c * s;
  _1 = c + 3;
  a2 = s * _1;
  _2 = c + 6;
  a3 = s * _2;
  _3 = a1 ^ a2;
  D.4554 = a3 ^ _3;
  goto <D.4555>;
  <D.4555>:
  return D.4554;
}


