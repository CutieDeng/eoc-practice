
;; Function f1 (f1, funcdef_no=1, decl_uid=4468, cgraph_uid=2, symbol_order=1)

void f1 (long int a)
{
  char b[32];

  _1 = fmt (&b, a);
  use (_1);
  b = {CLOBBER(eos)};
  return;
}



;; Function fmt (fmt, funcdef_no=0, decl_uid=4465, cgraph_uid=1, symbol_order=0)

char * fmt (char * buf, long int v)
{
  char * D.4488;

  if (v == -1) goto <D.4485>; else goto <D.4486>;
  <D.4485>:
  _1 = __builtin_object_size (buf, 1);
  __builtin___snprintf_chk (buf, 32, 0, _1, "NONE");
  goto <D.4487>;
  <D.4486>:
  _2 = __builtin_object_size (buf, 1);
  __builtin___snprintf_chk (buf, 32, 0, _2, "%ld", v);
  <D.4487>:
  D.4488 = buf;
  goto <D.4489>;
  <D.4489>:
  return D.4488;
}



;; Function f2 (f2, funcdef_no=2, decl_uid=4473, cgraph_uid=3, symbol_order=2)

void f2 (long int a, long int c)
{
  char d[32];
  char b[32];

  _1 = fmt (&b, a);
  use (_1);
  _2 = fmt (&d, c);
  use (_2);
  b = {CLOBBER(eos)};
  d = {CLOBBER(eos)};
  return;
}



;; Function f3 (f3, funcdef_no=3, decl_uid=4478, cgraph_uid=4, symbol_order=3)

void f3 (char * p)
{
  __builtin_snprintf (p, 8, "x");
  return;
}



;; Function f4 (f4, funcdef_no=4, decl_uid=4482, cgraph_uid=5, symbol_order=4)

void f4 (char * p, int n)
{
  __builtin___snprintf_chk (p, 16, 1, 8, "%d", n);
  return;
}


