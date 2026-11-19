
;; Function f1 (f1, funcdef_no=1, decl_uid=3611, cgraph_uid=2, symbol_order=1)

void f1 (long int a)
{
  char b[32];

  _1 = fmt (&b, a);
  use (_1);
  b = {CLOBBER(eol)};
  return;
}



;; Function fmt (fmt, funcdef_no=0, decl_uid=3608, cgraph_uid=1, symbol_order=0)

char * fmt (char * buf, long int v)
{
  char * D.3631;

  if (v == -1) goto <D.3628>; else goto <D.3629>;
  <D.3628>:
  _1 = __builtin_object_size (buf, 1);
  __builtin___snprintf_chk (buf, 32, 0, _1, "NONE");
  goto <D.3630>;
  <D.3629>:
  _2 = __builtin_object_size (buf, 1);
  __builtin___snprintf_chk (buf, 32, 0, _2, "%ld", v);
  <D.3630>:
  D.3631 = buf;
  goto <D.3632>;
  <D.3632>:
  return D.3631;
}



;; Function f2 (f2, funcdef_no=2, decl_uid=3616, cgraph_uid=3, symbol_order=2)

void f2 (long int a, long int c)
{
  char d[32];
  char b[32];

  _1 = fmt (&b, a);
  use (_1);
  _2 = fmt (&d, c);
  use (_2);
  b = {CLOBBER(eol)};
  d = {CLOBBER(eol)};
  return;
}



;; Function f3 (f3, funcdef_no=3, decl_uid=3621, cgraph_uid=4, symbol_order=3)

void f3 (char * p)
{
  __builtin_snprintf (p, 8, "x");
  return;
}



;; Function f4 (f4, funcdef_no=4, decl_uid=3625, cgraph_uid=5, symbol_order=4)

void f4 (char * p, int n)
{
  __builtin___snprintf_chk (p, 16, 1, 8, "%d", n);
  return;
}


