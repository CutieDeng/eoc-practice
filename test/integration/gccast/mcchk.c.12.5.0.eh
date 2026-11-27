
;; Function f (f, funcdef_no=0, decl_uid=3616, cgraph_uid=1, symbol_order=1)

int f (unsigned char * cdb)
{
  unsigned char n;
  struct cbw c;
  int D.3634;

  _1 = *cdb;
  _2 = (int) _1;
  n = lens[_2];
  if (n == 0) goto <D.3631>; else goto <D.3633>;
  <D.3633>:
  if (n > 16) goto <D.3631>; else goto <D.3632>;
  <D.3631>:
  D.3634 = -1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3636>;
  <D.3632>:
  __builtin_memset (&c, 0, 32);
  c.cblen = n;
  _3 = (long unsigned int) n;
  __builtin___memcpy_chk (&c.cb, cdb, _3, 17);
  use (&c);
  D.3634 = 0;
  goto <D.3636>;
  <D.3636>:
  c = {CLOBBER(eol)};
  goto <D.3635>;
  <D.3635>:
  return D.3634;
}



;; Function g (g, funcdef_no=1, decl_uid=3621, cgraph_uid=2, symbol_order=2)

int g (unsigned char * cdb)
{
  unsigned char n;
  struct cbw c;
  int D.3640;

  _1 = *cdb;
  _2 = (int) _1;
  n = lens[_2];
  if (n == 0) goto <D.3637>; else goto <D.3639>;
  <D.3639>:
  if (n > 17) goto <D.3637>; else goto <D.3638>;
  <D.3637>:
  D.3640 = -1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3642>;
  <D.3638>:
  __builtin_memset (&c, 0, 32);
  _3 = (long unsigned int) n;
  __builtin___memcpy_chk (&c.cb, cdb, _3, 17);
  use (&c);
  D.3640 = 0;
  goto <D.3642>;
  <D.3642>:
  c = {CLOBBER(eol)};
  goto <D.3641>;
  <D.3641>:
  return D.3640;
}



;; Function h (h, funcdef_no=2, decl_uid=3626, cgraph_uid=3, symbol_order=3)

int h (unsigned char * cdb)
{
  unsigned char n;
  struct cbw c;
  int D.3646;

  _1 = *cdb;
  _2 = (int) _1;
  n = lens[_2];
  if (n == 0) goto <D.3643>; else goto <D.3645>;
  <D.3645>:
  if (n > 20) goto <D.3643>; else goto <D.3644>;
  <D.3643>:
  D.3646 = -1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3648>;
  <D.3644>:
  __builtin_memset (&c, 0, 32);
  _3 = (long unsigned int) n;
  __builtin___memcpy_chk (&c.cb, cdb, _3, 17);
  use (&c);
  D.3646 = 0;
  goto <D.3648>;
  <D.3648>:
  c = {CLOBBER(eol)};
  goto <D.3647>;
  <D.3647>:
  return D.3646;
}


