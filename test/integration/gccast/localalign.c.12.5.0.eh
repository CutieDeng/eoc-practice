
;; Function arr (arr, funcdef_no=0, decl_uid=3609, cgraph_uid=1, symbol_order=0)

void arr ()
{
  unsigned char a[16];

  use (&a);
  a.0_1 = (long unsigned int) &a;
  _2 = a.0_1 & 7;
  sink (_2);
  _3 = (long unsigned int) &a[3];
  _4 = _3 & 7;
  sink (_4);
  a = {CLOBBER(eol)};
  return;
}



;; Function rec (rec, funcdef_no=1, decl_uid=3615, cgraph_uid=2, symbol_order=1)

void rec ()
{
  struct S s;

  use (&s);
  s.1_1 = (long unsigned int) &s;
  _2 = s.1_1 & 7;
  sink (_2);
  s = {CLOBBER(eol)};
  return;
}



;; Function uni (uni, funcdef_no=2, decl_uid=3622, cgraph_uid=3, symbol_order=2)

void uni ()
{
  union U u;

  use (&u);
  u.2_1 = (long unsigned int) &u;
  _2 = u.2_1 & 7;
  sink (_2);
  u = {CLOBBER(eol)};
  return;
}



;; Function scalar (scalar, funcdef_no=3, decl_uid=3626, cgraph_uid=4, symbol_order=3)

void scalar ()
{
  char c;

  use (&c);
  c.3_1 = (long unsigned int) &c;
  _2 = c.3_1 & 7;
  sink (_2);
  c = {CLOBBER(eol)};
  return;
}


