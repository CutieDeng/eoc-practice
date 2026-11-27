
;; Function named (named, funcdef_no=1, decl_uid=4056, cgraph_uid=2, symbol_order=1)

int named (int a, int b)
{
  int n;
  char buf[64];
  int D.4070;

  n = __builtin_snprintf (&buf, 64, "a=%d b=%d", a, b);
  put (&buf);
  D.4070 = n;
  goto <D.4072>;
  <D.4072>:
  buf = {CLOBBER(eol)};
  goto <D.4071>;
  <D.4071>:
  return D.4070;
}



;; Function plain (plain, funcdef_no=2, decl_uid=4061, cgraph_uid=3, symbol_order=2)

void plain (const char * s)
{
  char buf[32];

  __builtin_snprintf (&buf, 32, "%s", s);
  put (&buf);
  buf = {CLOBBER(eol)};
  return;
}



;; Function over (over, funcdef_no=3, decl_uid=4065, cgraph_uid=4, symbol_order=3)

int over (int a)
{
  int n;
  char buf[16];
  int D.4073;

  n = __builtin___snprintf_chk (&buf, 32, 0, 16, "%d", a);
  put (&buf);
  D.4073 = n;
  goto <D.4075>;
  <D.4075>:
  buf = {CLOBBER(eol)};
  goto <D.4074>;
  <D.4074>:
  return D.4073;
}


