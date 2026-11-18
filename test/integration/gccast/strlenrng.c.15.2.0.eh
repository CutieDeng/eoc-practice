
;; Function append (append, funcdef_no=0, decl_uid=4466, cgraph_uid=1, symbol_order=0)

long unsigned int append (char * dst, const char * src, long unsigned int size)
{
  char * p;
  long unsigned int len;
  long unsigned int D.4499;

  len = strlen (dst);
  p = dst + len;
  goto <D.4471>;
  <D.4472>:
  src.0_1 = src;
  src = src.0_1 + 1;
  p.1_2 = p;
  p = p.1_2 + 1;
  _3 = *src.0_1;
  *p.1_2 = _3;
  len = len + 1;
  <D.4471>:
  _4 = *src;
  if (_4 != 0) goto <D.4498>; else goto <D.4470>;
  <D.4498>:
  _5 = size + 18446744073709551615;
  if (len < _5) goto <D.4472>; else goto <D.4470>;
  <D.4470>:
  _6 = dst + len;
  *_6 = 0;
  D.4499 = len;
  goto <D.4500>;
  <D.4500>:
  return D.4499;
}



;; Function both (both, funcdef_no=1, decl_uid=4475, cgraph_uid=2, symbol_order=1)

long unsigned int both (const char * s, int f)
{
  long unsigned int n;
  long unsigned int D.4504;

  if (f != 0) goto <D.4501>; else goto <D.4502>;
  <D.4501>:
  n = strlen (s);
  goto <D.4503>;
  <D.4502>:
  _1 = s + 1;
  n = strlen (_1);
  <D.4503>:
  D.4504 = n + 1;
  goto <D.4505>;
  <D.4505>:
  return D.4504;
}



;; Function offset2 (offset2, funcdef_no=2, decl_uid=4481, cgraph_uid=3, symbol_order=2)

char * offset2 (char * p, long unsigned int a, long unsigned int b)
{
  char * q;
  char * D.4506;

  q = p + a;
  D.4506 = q + b;
  goto <D.4507>;
  <D.4507>:
  return D.4506;
}



;; Function offset2used (offset2used, funcdef_no=3, decl_uid=4488, cgraph_uid=4, symbol_order=3)

char * offset2used (char * p, long unsigned int a, long unsigned int b, char * * o)
{
  char * q;
  char * D.4508;

  q = p + a;
  *o = q;
  D.4508 = q + b;
  goto <D.4509>;
  <D.4509>:
  return D.4508;
}



;; Function pick (pick, funcdef_no=4, decl_uid=4494, cgraph_uid=5, symbol_order=4)

long unsigned int pick (const char * a, const char * b, int f)
{
  const char * s;
  long unsigned int D.4513;

  if (f != 0) goto <D.4510>; else goto <D.4511>;
  <D.4510>:
  s = a;
  goto <D.4512>;
  <D.4511>:
  s = b;
  <D.4512>:
  D.4513 = strlen (s);
  goto <D.4514>;
  <D.4514>:
  return D.4513;
}


