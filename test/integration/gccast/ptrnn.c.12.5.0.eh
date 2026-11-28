
;; Function f (f, funcdef_no=0, decl_uid=3610, cgraph_uid=1, symbol_order=0)

void f (char * * argv, int j)
{
  char d;
  char c;
  long unsigned int i;
  long unsigned int n;
  char * s;

  _1 = (long unsigned int) j;
  _2 = _1 * 8;
  _3 = argv + _2;
  s = *_3;
  n = strlen (s);
  c = *s;
  d = MEM[(char *)s + 1B];
  _4 = c == 45;
  _5 = d == 47;
  _6 = _4 | _5;
  if (_6 != 0) goto <D.3622>; else goto <D.3623>;
  <D.3622>:
  if (n > 1) goto <D.3624>; else goto <D.3625>;
  <D.3624>:
  i = 0;
  goto <D.3620>;
  <D.3619>:
  _7 = s + i;
  _8 = *_7;
  if (_8 == 58) goto <D.3626>; else goto <D.3627>;
  <D.3626>:
  goto <D.3617>;
  <D.3627>:
  i = i + 1;
  <D.3620>:
  if (i < n) goto <D.3619>; else goto <D.3617>;
  <D.3617>:
  _9 = (int) i;
  use (_9);
  <D.3625>:
  <D.3623>:
  return;
}


