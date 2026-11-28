
;; Function main (main, funcdef_no=0, decl_uid=3610, cgraph_uid=1, symbol_order=0)

int main (int argc, char * * argv)
{
  char * old;
  _Bool dbg;
  int D.3640;

  dbg = 0;
  old = 0B;
  if (argc > 1) goto <D.3636>; else goto <D.3637>;
  <D.3636>:
  dbg = 1;
  <D.3637>:
  _1 = get ();
  if (_1 != 0) goto <D.3638>; else goto <D.3639>;
  <D.3638>:
  D.3640 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3645>;
  <D.3639>:
  if (old == 0B) goto <D.3641>; else goto <D.3642>;
  <D.3641>:
  _2 = ~dbg;
  if (_2 != 0) goto <D.3643>; else goto <D.3644>;
  <D.3643>:
  set (1);
  <D.3644>:
  <D.3642>:
  D.3640 = 0;
  goto <D.3645>;
  D.3640 = 0;
  goto <D.3645>;
  <D.3645>:
  return D.3640;
}



;; Function f (f, funcdef_no=1, decl_uid=3615, cgraph_uid=2, symbol_order=1)

int f (int x)
{
  int D.3646;

  _1 = x & 1;
  _2 = _1 == 0;
  D.3646 = (int) _2;
  goto <D.3647>;
  <D.3647>:
  return D.3646;
}



;; Function g (g, funcdef_no=2, decl_uid=3618, cgraph_uid=3, symbol_order=2)

int g (int y)
{
  int x;
  int D.3648;

  x = y & 3;
  set (x);
  _1 = ~x;
  D.3648 = _1 & 3;
  goto <D.3649>;
  <D.3649>:
  return D.3648;
}



;; Function h (h, funcdef_no=3, decl_uid=3622, cgraph_uid=4, symbol_order=3)

int h (int x)
{
  int m;
  int D.3650;

  m = -1;
  D.3650 = x ^ m;
  goto <D.3651>;
  <D.3651>:
  return D.3650;
}



;; Function k (k, funcdef_no=4, decl_uid=3627, cgraph_uid=5, symbol_order=4)

int k (int a, int b)
{
  _Bool one;
  _Bool c;
  int D.3652;

  c = a < b;
  one = 1;
  _1 = c ^ one;
  D.3652 = (int) _1;
  goto <D.3653>;
  <D.3653>:
  return D.3652;
}



;; Function e (e, funcdef_no=5, decl_uid=3632, cgraph_uid=6, symbol_order=5)

int e ()
{
  short unsigned int t;
  int D.3656;

  t = 48640;
  t.0_1 = &t;
  _2 = MEM[(unsigned char *)t.0_1];
  if (_2 == 190) goto <D.3654>; else goto <D.3655>;
  <D.3654>:
  D.3656 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3660>;
  <D.3655>:
  _3 = &t + 1;
  _4 = *_3;
  if (_4 == 190) goto <D.3657>; else goto <D.3658>;
  <D.3657>:
  D.3656 = 2;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3660>;
  <D.3658>:
  D.3656 = 0;
  goto <D.3660>;
  <D.3660>:
  t = {CLOBBER(eol)};
  goto <D.3659>;
  <D.3659>:
  return D.3656;
}


