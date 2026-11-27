
;; Function named (named, funcdef_no=1, decl_uid=4913, cgraph_uid=2, symbol_order=1)

int named (int a, int b)
{
  int n;
  char buf[64];

  <bb 2> [local count: 1073741824]:
  n_5 = __builtin_snprintf (&buf, 64, "a=%d b=%d", a_2(D), b_3(D));
  put (&buf);
  buf ={v} {CLOBBER(eos)};
  return n_5;

}



;; Function plain (plain, funcdef_no=2, decl_uid=4918, cgraph_uid=3, symbol_order=2)

void plain (const char * s)
{
  char buf[32];

  <bb 2> [local count: 1073741824]:
  __builtin_snprintf (&buf, 32, "%s", s_2(D));
  put (&buf);
  buf ={v} {CLOBBER(eos)};
  return;

}



;; Function over (over, funcdef_no=3, decl_uid=4922, cgraph_uid=4, symbol_order=3)

int over (int a)
{
  int n;
  char buf[16];

  <bb 2> [local count: 1073741824]:
  n_4 = __builtin___snprintf_chk (&buf, 32, 0, 16, "%d", a_2(D));
  put (&buf);
  buf ={v} {CLOBBER(eos)};
  return n_4;

}


