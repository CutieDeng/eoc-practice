
;; Function big (big, funcdef_no=0, decl_uid=4465, cgraph_uid=1, symbol_order=0)

int big (int a)
{
  char b2[64];
  char buf[1024];
  int D.4494;

  use (&buf, a);
  use (&b2, a);
  _1 = buf[0];
  _2 = (int) _1;
  _3 = b2[1];
  _4 = (int) _3;
  D.4494 = _2 + _4;
  goto <D.4496>;
  <D.4496>:
  buf = {CLOBBER(eos)};
  b2 = {CLOBBER(eos)};
  goto <D.4495>;
  <D.4495>:
  return D.4494;
}



;; Function small (small, funcdef_no=1, decl_uid=4470, cgraph_uid=2, symbol_order=1)

int small (int a)
{
  char buf[16];
  int D.4497;

  use (&buf, a);
  _1 = buf[0];
  D.4497 = (int) _1;
  goto <D.4499>;
  <D.4499>:
  buf = {CLOBBER(eos)};
  goto <D.4498>;
  <D.4498>:
  return D.4497;
}



;; Function caller (caller, funcdef_no=2, decl_uid=4474, cgraph_uid=3, symbol_order=2)

int caller (int x)
{
  int r;
  char own[8];
  int D.4501;
  int D.4500;

  use (&own, x);
  r = small (x);
  D.4500 = big (x);
  r = D.4500 + r;
  _1 = own[0];
  _2 = (int) _1;
  D.4501 = r + _2;
  goto <D.4503>;
  <D.4503>:
  own = {CLOBBER(eos)};
  goto <D.4502>;
  <D.4502>:
  return D.4501;
}



;; Function mid (mid, funcdef_no=3, decl_uid=4479, cgraph_uid=4, symbol_order=3)

int mid (int a)
{
  char buf[300];
  int D.4504;

  use (&buf, a);
  _1 = buf[0];
  D.4504 = (int) _1;
  goto <D.4506>;
  <D.4506>:
  buf = {CLOBBER(eos)};
  goto <D.4505>;
  <D.4505>:
  return D.4504;
}



;; Function caller2 (caller2, funcdef_no=4, decl_uid=4483, cgraph_uid=5, symbol_order=4)

int caller2 (int x)
{
  char own[512];
  int D.4507;

  use (&own, x);
  _1 = mid (x);
  _2 = own[1];
  _3 = (int) _2;
  D.4507 = _1 + _3;
  goto <D.4509>;
  <D.4509>:
  own = {CLOBBER(eos)};
  goto <D.4508>;
  <D.4508>:
  return D.4507;
}



;; Function tiny (tiny, funcdef_no=5, decl_uid=4487, cgraph_uid=6, symbol_order=5)

int tiny (int a)
{
  char buf[200];
  int D.4510;

  use (&buf, a);
  _1 = buf[2];
  D.4510 = (int) _1;
  goto <D.4512>;
  <D.4512>:
  buf = {CLOBBER(eos)};
  goto <D.4511>;
  <D.4511>:
  return D.4510;
}



;; Function caller3 (caller3, funcdef_no=6, decl_uid=4491, cgraph_uid=7, symbol_order=6)

int caller3 (int x)
{
  int D.4513;

  _1 = tiny (x);
  D.4513 = _1 + 1;
  goto <D.4514>;
  <D.4514>:
  return D.4513;
}


