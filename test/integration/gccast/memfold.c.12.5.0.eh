
;; Function f_snp (f_snp, funcdef_no=1, decl_uid=4260, cgraph_uid=2, symbol_order=1)

void f_snp ()
{
  char big[32];
  char buf[4];

  __builtin_snprintf (&buf, 4, "???");
  __builtin_snprintf (&big, 32, "a longer constant");
  use (&buf);
  use (&big);
  buf = {CLOBBER(eol)};
  big = {CLOBBER(eol)};
  return;
}



;; Function f_struct (f_struct, funcdef_no=2, decl_uid=4265, cgraph_uid=3, symbol_order=2)

void f_struct (const struct S * q)
{
  struct S t;
  struct S s;

  t = *q;
  MEM <unsigned char[12]> [(char * {ref-all})&s] = MEM <unsigned char[12]> [(char * {ref-all})&t];
  uses (&s);
  s = {CLOBBER(eol)};
  t = {CLOBBER(eol)};
  return;
}



;; Function f_str (f_str, funcdef_no=3, decl_uid=4270, cgraph_uid=4, symbol_order=3)

void f_str ()
{
  char b[10];
  char a[6];

  MEM <unsigned char[6]> [(char * {ref-all})&a] = MEM <unsigned char[6]> [(char * {ref-all})"hello"];
  MEM <unsigned char[10]> [(char * {ref-all})&b] = MEM <unsigned char[10]> [(char * {ref-all})"ninechars"];
  use (&a);
  use (&b);
  a = {CLOBBER(eol)};
  b = {CLOBBER(eol)};
  return;
}



;; Function f_ret (f_ret, funcdef_no=4, decl_uid=4275, cgraph_uid=5, symbol_order=4)

char * f_ret ()
{
  static char out[6];
  char * D.4279;

  MEM <unsigned char[6]> [(char * {ref-all})&out] = MEM <unsigned char[6]> [(char * {ref-all})"xyzw1"];
  D.4279 = &out;
  goto <D.4280>;
  <D.4280>:
  return D.4279;
}


