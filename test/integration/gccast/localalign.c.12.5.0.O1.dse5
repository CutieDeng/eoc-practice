
;; Function arr (arr, funcdef_no=0, decl_uid=3609, cgraph_uid=1, symbol_order=0)

void arr ()
{
  unsigned char a[16];

  <bb 2> [local count: 1073741824]:
  use (&a);
  sink (0);
  sink (3);
  a ={v} {CLOBBER(eol)};
  return;

}



;; Function rec (rec, funcdef_no=1, decl_uid=3615, cgraph_uid=2, symbol_order=1)

void rec ()
{
  struct S s;

  <bb 2> [local count: 1073741824]:
  use (&s);
  sink (0);
  s ={v} {CLOBBER(eol)};
  return;

}



;; Function uni (uni, funcdef_no=2, decl_uid=3622, cgraph_uid=3, symbol_order=2)

void uni ()
{
  union U u;

  <bb 2> [local count: 1073741824]:
  use (&u);
  sink (0);
  u ={v} {CLOBBER(eol)};
  return;

}



;; Function scalar (scalar, funcdef_no=3, decl_uid=3626, cgraph_uid=4, symbol_order=3)

void scalar ()
{
  char c;
  long unsigned int c.3_1;
  long unsigned int _2;

  <bb 2> [local count: 1073741824]:
  use (&c);
  c.3_1 = (long unsigned int) &c;
  _2 = c.3_1 & 7;
  sink (_2);
  c ={v} {CLOBBER(eol)};
  return;

}


