
;; Function f (f, funcdef_no=0, decl_uid=4473, cgraph_uid=2, symbol_order=1)

int f (unsigned char * cdb)
{
  unsigned char n;
  struct cbw c;
  int D.4491;

  _1 = *cdb;
  _2 = (int) _1;
  n = lens[_2];
  if (n == 0) goto <D.4488>; else goto <D.4490>;
  <D.4490>:
  if (n > 16) goto <D.4488>; else goto <D.4489>;
  <D.4488>:
  D.4491 = -1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4493>;
  <D.4489>:
  __builtin_memset (&c, 0, 32);
  c.cblen = n;
  _3 = (long unsigned int) n;
  __builtin___memcpy_chk (&c.cb, cdb, _3, 17);
  use (&c);
  D.4491 = 0;
  goto <D.4493>;
  <D.4493>:
  c = {CLOBBER(eos)};
  goto <D.4492>;
  <D.4492>:
  return D.4491;
}



;; Function g (g, funcdef_no=1, decl_uid=4478, cgraph_uid=3, symbol_order=2)

int g (unsigned char * cdb)
{
  unsigned char n;
  struct cbw c;
  int D.4497;

  _1 = *cdb;
  _2 = (int) _1;
  n = lens[_2];
  if (n == 0) goto <D.4494>; else goto <D.4496>;
  <D.4496>:
  if (n > 17) goto <D.4494>; else goto <D.4495>;
  <D.4494>:
  D.4497 = -1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4499>;
  <D.4495>:
  __builtin_memset (&c, 0, 32);
  _3 = (long unsigned int) n;
  __builtin___memcpy_chk (&c.cb, cdb, _3, 17);
  use (&c);
  D.4497 = 0;
  goto <D.4499>;
  <D.4499>:
  c = {CLOBBER(eos)};
  goto <D.4498>;
  <D.4498>:
  return D.4497;
}



;; Function h (h, funcdef_no=2, decl_uid=4483, cgraph_uid=4, symbol_order=3)

int h (unsigned char * cdb)
{
  unsigned char n;
  struct cbw c;
  int D.4503;

  _1 = *cdb;
  _2 = (int) _1;
  n = lens[_2];
  if (n == 0) goto <D.4500>; else goto <D.4502>;
  <D.4502>:
  if (n > 20) goto <D.4500>; else goto <D.4501>;
  <D.4500>:
  D.4503 = -1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4505>;
  <D.4501>:
  __builtin_memset (&c, 0, 32);
  _3 = (long unsigned int) n;
  __builtin___memcpy_chk (&c.cb, cdb, _3, 17);
  use (&c);
  D.4503 = 0;
  goto <D.4505>;
  <D.4505>:
  c = {CLOBBER(eos)};
  goto <D.4504>;
  <D.4504>:
  return D.4503;
}


