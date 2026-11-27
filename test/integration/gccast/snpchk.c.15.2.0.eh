
;; Function named (named, funcdef_no=1, decl_uid=4913, cgraph_uid=2, symbol_order=1)

int named (int a, int b)
{
  int n;
  char buf[64];
  int D.4927;

  n = __builtin_snprintf (&buf, 64, "a=%d b=%d", a, b);
  put (&buf);
  D.4927 = n;
  goto <D.4929>;
  <D.4929>:
  buf = {CLOBBER(eos)};
  goto <D.4928>;
  <D.4928>:
  return D.4927;
}



;; Function plain (plain, funcdef_no=2, decl_uid=4918, cgraph_uid=3, symbol_order=2)

void plain (const char * s)
{
  char buf[32];

  __builtin_snprintf (&buf, 32, "%s", s);
  put (&buf);
  buf = {CLOBBER(eos)};
  return;
}



;; Function over (over, funcdef_no=3, decl_uid=4922, cgraph_uid=4, symbol_order=3)

int over (int a)
{
  int n;
  char buf[16];
  int D.4930;

  n = __builtin___snprintf_chk (&buf, 32, 0, 16, "%d", a);
  put (&buf);
  D.4930 = n;
  goto <D.4932>;
  <D.4932>:
  buf = {CLOBBER(eos)};
  goto <D.4931>;
  <D.4931>:
  return D.4930;
}


