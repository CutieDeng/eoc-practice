
;; Function f_snp (f_snp, funcdef_no=1, decl_uid=5117, cgraph_uid=2, symbol_order=1)

void f_snp ()
{
  char big[32];
  char buf[4];

  <bb 2> [local count: 1073741824]:
  __builtin_snprintf (&buf, 4, "???");
  __builtin_snprintf (&big, 32, "a longer constant");
  use (&buf);
  use (&big);
  buf ={v} {CLOBBER(eos)};
  big ={v} {CLOBBER(eos)};
  return;

}



;; Function f_struct (f_struct, funcdef_no=2, decl_uid=5122, cgraph_uid=3, symbol_order=2)

void f_struct (const struct S * q)
{
  struct S t;
  struct S s;

  <bb 2> [local count: 1073741824]:
  t = *q_2(D);
  MEM <unsigned char[12]> [(char * {ref-all})&s] = MEM <unsigned char[12]> [(char * {ref-all})&t];
  uses (&s);
  s ={v} {CLOBBER(eos)};
  t ={v} {CLOBBER(eos)};
  return;

}



;; Function f_str (f_str, funcdef_no=3, decl_uid=5127, cgraph_uid=4, symbol_order=3)

void f_str ()
{
  char b[10];
  char a[6];

  <bb 2> [local count: 1073741824]:
  MEM <unsigned char[6]> [(char * {ref-all})&a] = MEM <unsigned char[6]> [(char * {ref-all})"hello"];
  MEM <unsigned char[10]> [(char * {ref-all})&b] = MEM <unsigned char[10]> [(char * {ref-all})"ninechars"];
  use (&a);
  use (&b);
  a ={v} {CLOBBER(eos)};
  b ={v} {CLOBBER(eos)};
  return;

}



;; Function f_ret (f_ret, funcdef_no=4, decl_uid=5132, cgraph_uid=5, symbol_order=4)

char * f_ret ()
{
  static char out[6];

  <bb 2> [local count: 1073741824]:
  MEM <unsigned char[6]> [(char * {ref-all})&out] = MEM <unsigned char[6]> [(char * {ref-all})"xyzw1"];
  return &out;

}


