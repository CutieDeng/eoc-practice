
;; Function big (big, funcdef_no=0, decl_uid=3608, cgraph_uid=1, symbol_order=0)

int big (int a)
{
  char b2[64];
  char buf[1024];
  int D.3637;

  use (&buf, a);
  use (&b2, a);
  _1 = buf[0];
  _2 = (int) _1;
  _3 = b2[1];
  _4 = (int) _3;
  D.3637 = _2 + _4;
  goto <D.3639>;
  <D.3639>:
  buf = {CLOBBER(eol)};
  b2 = {CLOBBER(eol)};
  goto <D.3638>;
  <D.3638>:
  return D.3637;
}



;; Function small (small, funcdef_no=1, decl_uid=3613, cgraph_uid=2, symbol_order=1)

int small (int a)
{
  char buf[16];
  int D.3640;

  use (&buf, a);
  _1 = buf[0];
  D.3640 = (int) _1;
  goto <D.3642>;
  <D.3642>:
  buf = {CLOBBER(eol)};
  goto <D.3641>;
  <D.3641>:
  return D.3640;
}



;; Function caller (caller, funcdef_no=2, decl_uid=3617, cgraph_uid=3, symbol_order=2)

int caller (int x)
{
  int r;
  char own[8];
  int D.3644;
  int D.3643;

  use (&own, x);
  r = small (x);
  D.3643 = big (x);
  r = D.3643 + r;
  _1 = own[0];
  _2 = (int) _1;
  D.3644 = r + _2;
  goto <D.3646>;
  <D.3646>:
  own = {CLOBBER(eol)};
  goto <D.3645>;
  <D.3645>:
  return D.3644;
}



;; Function mid (mid, funcdef_no=3, decl_uid=3622, cgraph_uid=4, symbol_order=3)

int mid (int a)
{
  char buf[300];
  int D.3647;

  use (&buf, a);
  _1 = buf[0];
  D.3647 = (int) _1;
  goto <D.3649>;
  <D.3649>:
  buf = {CLOBBER(eol)};
  goto <D.3648>;
  <D.3648>:
  return D.3647;
}



;; Function caller2 (caller2, funcdef_no=4, decl_uid=3626, cgraph_uid=5, symbol_order=4)

int caller2 (int x)
{
  char own[512];
  int D.3650;

  use (&own, x);
  _1 = mid (x);
  _2 = own[1];
  _3 = (int) _2;
  D.3650 = _1 + _3;
  goto <D.3652>;
  <D.3652>:
  own = {CLOBBER(eol)};
  goto <D.3651>;
  <D.3651>:
  return D.3650;
}



;; Function tiny (tiny, funcdef_no=5, decl_uid=3630, cgraph_uid=6, symbol_order=5)

int tiny (int a)
{
  char buf[200];
  int D.3653;

  use (&buf, a);
  _1 = buf[2];
  D.3653 = (int) _1;
  goto <D.3655>;
  <D.3655>:
  buf = {CLOBBER(eol)};
  goto <D.3654>;
  <D.3654>:
  return D.3653;
}



;; Function caller3 (caller3, funcdef_no=6, decl_uid=3634, cgraph_uid=7, symbol_order=6)

int caller3 (int x)
{
  int D.3656;

  _1 = tiny (x);
  D.3656 = _1 + 1;
  goto <D.3657>;
  <D.3657>:
  return D.3656;
}


