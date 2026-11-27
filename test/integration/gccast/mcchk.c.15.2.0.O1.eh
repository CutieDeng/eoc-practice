
;; Function f (f, funcdef_no=0, decl_uid=4473, cgraph_uid=2, symbol_order=1)

int f (unsigned char * cdb)
{
  unsigned char n;
  struct cbw c;
  int D.4490;

  _1 = *cdb;
  _2 = (int) _1;
  n = lens[_2];
  _3 = n + 255;
  if (_3 > 15) goto <D.4488>; else goto <D.4489>;
  <D.4488>:
  D.4490 = -1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4492>;
  <D.4489>:
  __builtin_memset (&c, 0, 32);
  c.cblen = n;
  _4 = (long unsigned int) n;
  __builtin___memcpy_chk (&c.cb, cdb, _4, 17);
  use (&c);
  D.4490 = 0;
  goto <D.4492>;
  <D.4492>:
  c = {CLOBBER(eos)};
  goto <D.4491>;
  <D.4491>:
  return D.4490;
}



;; Function g (g, funcdef_no=1, decl_uid=4478, cgraph_uid=3, symbol_order=2)

int g (unsigned char * cdb)
{
  unsigned char n;
  struct cbw c;
  int D.4495;

  _1 = *cdb;
  _2 = (int) _1;
  n = lens[_2];
  _3 = n + 255;
  if (_3 > 16) goto <D.4493>; else goto <D.4494>;
  <D.4493>:
  D.4495 = -1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4497>;
  <D.4494>:
  __builtin_memset (&c, 0, 32);
  _4 = (long unsigned int) n;
  __builtin___memcpy_chk (&c.cb, cdb, _4, 17);
  use (&c);
  D.4495 = 0;
  goto <D.4497>;
  <D.4497>:
  c = {CLOBBER(eos)};
  goto <D.4496>;
  <D.4496>:
  return D.4495;
}



;; Function h (h, funcdef_no=2, decl_uid=4483, cgraph_uid=4, symbol_order=3)

int h (unsigned char * cdb)
{
  unsigned char n;
  struct cbw c;
  int D.4500;

  _1 = *cdb;
  _2 = (int) _1;
  n = lens[_2];
  _3 = n + 255;
  if (_3 > 19) goto <D.4498>; else goto <D.4499>;
  <D.4498>:
  D.4500 = -1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4502>;
  <D.4499>:
  __builtin_memset (&c, 0, 32);
  _4 = (long unsigned int) n;
  __builtin___memcpy_chk (&c.cb, cdb, _4, 17);
  use (&c);
  D.4500 = 0;
  goto <D.4502>;
  <D.4502>:
  c = {CLOBBER(eos)};
  goto <D.4501>;
  <D.4501>:
  return D.4500;
}


