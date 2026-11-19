
;; Function f_int (f_int, funcdef_no=0, decl_uid=4776, cgraph_uid=1, symbol_order=0)

void f_int ()
{
  int x;

  MEM <int> [(void *)&x] = 0;
  use (&x);
  x = {CLOBBER(eos)};
  return;
}



;; Function f_ccp (f_ccp, funcdef_no=1, decl_uid=4780, cgraph_uid=2, symbol_order=1)

void f_ccp (int k)
{
  char * p;
  char buf[64];

  p = &buf + 8;
  _1 = __builtin_object_size (p, 0);
  __builtin___memset_chk (p, k, 16, _1);
  use (&buf);
  buf = {CLOBBER(eos)};
  return;
}



;; Function f_over (f_over, funcdef_no=2, decl_uid=4785, cgraph_uid=3, symbol_order=2)

void f_over ()
{
  char * p;
  char buf[8];

  p = &buf + 4;
  _1 = __builtin_object_size (p, 0);
  __builtin___memset_chk (p, 0, 16, _1);
  use (&buf);
  buf = {CLOBBER(eos)};
  return;
}


