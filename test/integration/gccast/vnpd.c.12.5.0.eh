
;; Function le16 (le16, funcdef_no=0, decl_uid=3615, cgraph_uid=1, symbol_order=0)

short unsigned int le16 ()
{
  union u16 t;
  short unsigned int D.3631;

  t.b[1] = 18;
  t.b[0] = 52;
  D.3631 = t.h;
  goto <D.3633>;
  <D.3633>:
  t = {CLOBBER(eol)};
  goto <D.3632>;
  <D.3632>:
  return D.3631;
}



;; Function skip (skip, funcdef_no=1, decl_uid=3619, cgraph_uid=2, symbol_order=1)

int skip (unsigned char n)
{
  union u32 t;
  int D.3634;

  t.s[1] = 7;
  t.b[1] = n;
  t.s[0] = 513;
  D.3634 = t.i;
  goto <D.3636>;
  <D.3636>:
  t = {CLOBBER(eol)};
  goto <D.3635>;
  <D.3635>:
  return D.3634;
}



;; Function neg (neg, funcdef_no=2, decl_uid=3623, cgraph_uid=3, symbol_order=2)

short int neg ()
{
  union s16 t;
  short int D.3637;

  t.b[0] = -128;
  t.b[1] = -1;
  D.3637 = t.h;
  goto <D.3639>;
  <D.3639>:
  t = {CLOBBER(eol)};
  goto <D.3638>;
  <D.3638>:
  return D.3637;
}



;; Function var (var, funcdef_no=3, decl_uid=3627, cgraph_uid=4, symbol_order=3)

short unsigned int var (unsigned char n)
{
  union u16 t;
  short unsigned int D.3640;

  t.b[1] = 1;
  t.b[0] = n;
  D.3640 = t.h;
  goto <D.3642>;
  <D.3642>:
  t = {CLOBBER(eol)};
  goto <D.3641>;
  <D.3641>:
  return D.3640;
}


