
;; Function append (append, funcdef_no=0, decl_uid=3609, cgraph_uid=1, symbol_order=0)

long unsigned int append (char * dst, const char * src, long unsigned int size)
{
  char * p;
  long unsigned int len;
  long unsigned int D.3642;

  len = strlen (dst);
  p = dst + len;
  goto <D.3614>;
  <D.3615>:
  src.0_1 = src;
  src = src.0_1 + 1;
  p.1_2 = p;
  p = p.1_2 + 1;
  _3 = *src.0_1;
  *p.1_2 = _3;
  len = len + 1;
  <D.3614>:
  _4 = *src;
  if (_4 != 0) goto <D.3641>; else goto <D.3613>;
  <D.3641>:
  _5 = size + 18446744073709551615;
  if (len < _5) goto <D.3615>; else goto <D.3613>;
  <D.3613>:
  _6 = dst + len;
  *_6 = 0;
  D.3642 = len;
  goto <D.3643>;
  <D.3643>:
  return D.3642;
}



;; Function both (both, funcdef_no=1, decl_uid=3618, cgraph_uid=2, symbol_order=1)

long unsigned int both (const char * s, int f)
{
  long unsigned int n;
  long unsigned int D.3648;
  long unsigned int iftmp.2;

  if (f != 0) goto <D.3645>; else goto <D.3646>;
  <D.3645>:
  iftmp.2 = strlen (s);
  goto <D.3647>;
  <D.3646>:
  _1 = s + 1;
  iftmp.2 = strlen (_1);
  <D.3647>:
  n = iftmp.2;
  D.3648 = n + 1;
  goto <D.3649>;
  <D.3649>:
  return D.3648;
}



;; Function offset2 (offset2, funcdef_no=2, decl_uid=3624, cgraph_uid=3, symbol_order=2)

char * offset2 (char * p, long unsigned int a, long unsigned int b)
{
  char * q;
  char * D.3650;

  q = p + a;
  D.3650 = q + b;
  goto <D.3651>;
  <D.3651>:
  return D.3650;
}



;; Function offset2used (offset2used, funcdef_no=3, decl_uid=3631, cgraph_uid=4, symbol_order=3)

char * offset2used (char * p, long unsigned int a, long unsigned int b, char * * o)
{
  char * q;
  char * D.3652;

  q = p + a;
  *o = q;
  D.3652 = q + b;
  goto <D.3653>;
  <D.3653>:
  return D.3652;
}



;; Function pick (pick, funcdef_no=4, decl_uid=3637, cgraph_uid=5, symbol_order=4)

long unsigned int pick (const char * a, const char * b, int f)
{
  const char * s;
  long unsigned int D.3658;
  const char * iftmp.3;

  if (f != 0) goto <D.3655>; else goto <D.3656>;
  <D.3655>:
  iftmp.3 = a;
  goto <D.3657>;
  <D.3656>:
  iftmp.3 = b;
  <D.3657>:
  s = iftmp.3;
  D.3658 = strlen (s);
  goto <D.3659>;
  <D.3659>:
  return D.3658;
}


