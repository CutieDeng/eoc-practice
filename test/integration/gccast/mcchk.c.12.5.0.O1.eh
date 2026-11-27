
;; Function f (f, funcdef_no=0, decl_uid=3616, cgraph_uid=1, symbol_order=1)

int f (unsigned char * cdb)
{
  unsigned char n;
  struct cbw c;
  int D.3633;

  _1 = *cdb;
  _2 = (int) _1;
  n = lens[_2];
  _3 = n + 255;
  if (_3 > 15) goto <D.3631>; else goto <D.3632>;
  <D.3631>:
  D.3633 = -1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3635>;
  <D.3632>:
  __builtin_memset (&c, 0, 32);
  c.cblen = n;
  _4 = (long unsigned int) n;
  __builtin___memcpy_chk (&c.cb, cdb, _4, 17);
  use (&c);
  D.3633 = 0;
  goto <D.3635>;
  <D.3635>:
  c = {CLOBBER(eol)};
  goto <D.3634>;
  <D.3634>:
  return D.3633;
}



;; Function g (g, funcdef_no=1, decl_uid=3621, cgraph_uid=2, symbol_order=2)

int g (unsigned char * cdb)
{
  unsigned char n;
  struct cbw c;
  int D.3638;

  _1 = *cdb;
  _2 = (int) _1;
  n = lens[_2];
  _3 = n + 255;
  if (_3 > 16) goto <D.3636>; else goto <D.3637>;
  <D.3636>:
  D.3638 = -1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3640>;
  <D.3637>:
  __builtin_memset (&c, 0, 32);
  _4 = (long unsigned int) n;
  __builtin___memcpy_chk (&c.cb, cdb, _4, 17);
  use (&c);
  D.3638 = 0;
  goto <D.3640>;
  <D.3640>:
  c = {CLOBBER(eol)};
  goto <D.3639>;
  <D.3639>:
  return D.3638;
}



;; Function h (h, funcdef_no=2, decl_uid=3626, cgraph_uid=3, symbol_order=3)

int h (unsigned char * cdb)
{
  unsigned char n;
  struct cbw c;
  int D.3643;

  _1 = *cdb;
  _2 = (int) _1;
  n = lens[_2];
  _3 = n + 255;
  if (_3 > 19) goto <D.3641>; else goto <D.3642>;
  <D.3641>:
  D.3643 = -1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3645>;
  <D.3642>:
  __builtin_memset (&c, 0, 32);
  _4 = (long unsigned int) n;
  __builtin___memcpy_chk (&c.cb, cdb, _4, 17);
  use (&c);
  D.3643 = 0;
  goto <D.3645>;
  <D.3645>:
  c = {CLOBBER(eol)};
  goto <D.3644>;
  <D.3644>:
  return D.3643;
}


