
;; Function f_int (f_int, funcdef_no=0, decl_uid=3919, cgraph_uid=1, symbol_order=0)

void f_int ()
{
  int x;

  <bb 2> [local count: 1073741824]:
  MEM <int> [(void *)&x] = 0;
  use (&x);
  x ={v} {CLOBBER(eol)};
  return;

}



;; Function f_ccp (f_ccp, funcdef_no=1, decl_uid=3923, cgraph_uid=2, symbol_order=1)

void f_ccp (int k)
{
  char buf[64];

  <bb 2> [local count: 1073741824]:
  __builtin_memset (&MEM <char[64]> [(void *)&buf + 8B], k_2(D), 16);
  use (&buf);
  buf ={v} {CLOBBER(eol)};
  return;

}



;; Function f_over (f_over, funcdef_no=2, decl_uid=3928, cgraph_uid=3, symbol_order=2)

void f_over ()
{
  char buf[8];

  <bb 2> [local count: 1073741824]:
  __builtin___memset_chk (&MEM <char[8]> [(void *)&buf + 4B], 0, 16, 4);
  use (&buf);
  buf ={v} {CLOBBER(eol)};
  return;

}


