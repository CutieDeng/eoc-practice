
;; Function le16 (le16, funcdef_no=0, decl_uid=4472, cgraph_uid=1, symbol_order=0)

short unsigned int le16 ()
{
  union u16 t;
  short unsigned int D.4488;

  t.b[1] = 18;
  t.b[0] = 52;
  D.4488 = t.h;
  goto <D.4490>;
  <D.4490>:
  t = {CLOBBER(eos)};
  goto <D.4489>;
  <D.4489>:
  return D.4488;
}



;; Function skip (skip, funcdef_no=1, decl_uid=4476, cgraph_uid=2, symbol_order=1)

int skip (unsigned char n)
{
  union u32 t;
  int D.4491;

  t.s[1] = 7;
  t.b[1] = n;
  t.s[0] = 513;
  D.4491 = t.i;
  goto <D.4493>;
  <D.4493>:
  t = {CLOBBER(eos)};
  goto <D.4492>;
  <D.4492>:
  return D.4491;
}



;; Function neg (neg, funcdef_no=2, decl_uid=4480, cgraph_uid=3, symbol_order=2)

short int neg ()
{
  union s16 t;
  short int D.4494;

  t.b[0] = -128;
  t.b[1] = -1;
  D.4494 = t.h;
  goto <D.4496>;
  <D.4496>:
  t = {CLOBBER(eos)};
  goto <D.4495>;
  <D.4495>:
  return D.4494;
}



;; Function var (var, funcdef_no=3, decl_uid=4484, cgraph_uid=4, symbol_order=3)

short unsigned int var (unsigned char n)
{
  union u16 t;
  short unsigned int D.4497;

  t.b[1] = 1;
  t.b[0] = n;
  D.4497 = t.h;
  goto <D.4499>;
  <D.4499>:
  t = {CLOBBER(eos)};
  goto <D.4498>;
  <D.4498>:
  return D.4497;
}


