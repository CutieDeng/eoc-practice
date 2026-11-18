
;; Function f_err (f_err, funcdef_no=9, decl_uid=3655, cgraph_uid=10, symbol_order=9)

char * f_err (int e)
{
  char b[64];
  char * D.3683;

  _1 = mk_err (&b, 64, e);
  D.3683 = use (_1, 0B);
  goto <D.3685>;
  <D.3685>:
  b = {CLOBBER(eol)};
  goto <D.3684>;
  <D.3684>:
  return D.3683;
}



;; Function mk_err (mk_err, funcdef_no=0, decl_uid=3619, cgraph_uid=1, symbol_order=0)

char * mk_err (char * buf, long unsigned int size, int e)
{
  char * D.3686;

  ext (e, buf, size);
  D.3686 = buf;
  goto <D.3687>;
  <D.3687>:
  return D.3686;
}



;; Function f_ts (f_ts, funcdef_no=10, decl_uid=3659, cgraph_uid=11, symbol_order=10)

int f_ts ()
{
  int D.3688;

  gx.0_1 = gx;
  D.3688 = grow7 (gx.0_1);
  goto <D.3689>;
  <D.3689>:
  return D.3688;
}



;; Function grow7 (grow7, funcdef_no=1, decl_uid=3622, cgraph_uid=2, symbol_order=1)

int grow7 (int a)
{
  int D.3693;

  if (a == -1) goto <D.3690>; else goto <D.3691>;
  <D.3690>:
  g1 = a;
  goto <D.3692>;
  <D.3691>:
  _1 = a + 1;
  g2 = _1;
  _2 = a ^ 5;
  g3 = _2;
  <D.3692>:
  _3 = a * 3;
  _4 = a >> 1;
  D.3693 = _3 + _4;
  goto <D.3694>;
  <D.3694>:
  return D.3693;
}



;; Function f_add (f_add, funcdef_no=11, decl_uid=3662, cgraph_uid=12, symbol_order=11)

int f_add (int x)
{
  int D.3695;

  _1 = add1 (x);
  _2 = plain (x);
  D.3695 = _1 + _2;
  goto <D.3696>;
  <D.3696>:
  return D.3695;
}



;; Function add1 (add1, funcdef_no=2, decl_uid=3625, cgraph_uid=3, symbol_order=2)

int add1 (int x)
{
  int D.3697;

  D.3697 = x + 1;
  goto <D.3698>;
  <D.3698>:
  return D.3697;
}



;; Function plain (plain, funcdef_no=3, decl_uid=3628, cgraph_uid=4, symbol_order=3)

int plain (int x)
{
  int D.3699;

  D.3699 = x * 3;
  goto <D.3700>;
  <D.3700>:
  return D.3699;
}



;; Function f_big (f_big, funcdef_no=12, decl_uid=3666, cgraph_uid=13, symbol_order=12)

int f_big (int * p, int n)
{
  int D.3701;

  _1 = big (p, n);
  D.3701 = _1 + 1;
  goto <D.3702>;
  <D.3702>:
  return D.3701;
}



;; Function big (big, funcdef_no=4, decl_uid=3632, cgraph_uid=5, symbol_order=4)

int big (int * p, int n)
{
  int i;
  int s;
  int D.3703;

  s = 0;
  i = 0;
  goto <D.3639>;
  <D.3638>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = p + _2;
  _4 = *_3;
  _5 = (long unsigned int) i;
  _6 = _5 * 4;
  _7 = p + _6;
  _8 = *_7;
  _9 = _4 * _8;
  _10 = (long unsigned int) i;
  _11 = _10 * 4;
  _12 = p + _11;
  _13 = *_12;
  _14 = _9 + _13;
  s = s + _14;
  i = i + 1;
  <D.3639>:
  if (i < n) goto <D.3638>; else goto <D.3636>;
  <D.3636>:
  D.3703 = s;
  goto <D.3704>;
  <D.3704>:
  return D.3703;
}



;; Function f_big2 (f_big2, funcdef_no=13, decl_uid=3670, cgraph_uid=14, symbol_order=13)

int f_big2 (int * p, int n)
{
  int iftmp.1;
  int D.3705;

  if (n > 8) goto <D.3707>; else goto <D.3708>;
  <D.3707>:
  _1 = n + -1;
  iftmp.1 = big (p, _1);
  goto <D.3709>;
  <D.3708>:
  iftmp.1 = n;
  <D.3709>:
  D.3705 = iftmp.1;
  goto <D.3710>;
  <D.3710>:
  return D.3705;
}



;; Function f_twice (f_twice, funcdef_no=14, decl_uid=3673, cgraph_uid=15, symbol_order=14)

int f_twice (int x)
{
  int D.3711;

  _1 = twice (x);
  D.3711 = _1 * 2;
  goto <D.3712>;
  <D.3712>:
  return D.3711;
}



;; Function twice (twice, funcdef_no=5, decl_uid=3641, cgraph_uid=6, symbol_order=5)

int twice (int x)
{
  int D.3713;

  _1 = add1 (x);
  D.3713 = add1 (_1);
  goto <D.3714>;
  <D.3714>:
  return D.3713;
}



;; Function f_put (f_put, funcdef_no=15, decl_uid=3677, cgraph_uid=16, symbol_order=15)

void f_put (int * p, int n)
{
  put (p, n);
  _1 = p + 4;
  _2 = n + 1;
  put (_1, _2);
  return;
}



;; Function put (put, funcdef_no=6, decl_uid=3645, cgraph_uid=7, symbol_order=6)

void put (int * p, int v)
{
  *p = v;
  return;
}



;; Function f_logged (f_logged, funcdef_no=16, decl_uid=3680, cgraph_uid=17, symbol_order=16)

int f_logged ()
{
  int D.3715;

  gx.2_1 = gx;
  D.3715 = logged (gx.2_1, 3);
  goto <D.3716>;
  <D.3716>:
  return D.3715;
}



;; Function logged (logged, funcdef_no=8, decl_uid=3652, cgraph_uid=9, symbol_order=8)

int logged (int x, int y)
{
  int D.3717;

  note (x);
  _1 = x * y;
  _2 = x + _1;
  _3 = _2 - y;
  _4 = x >> 3;
  _5 = _3 ^ _4;
  _6 = y & x;
  D.3717 = _5 + _6;
  goto <D.3718>;
  <D.3718>:
  return D.3717;
}



;; Function note (note, funcdef_no=7, decl_uid=3648, cgraph_uid=8, symbol_order=7)

void note (int x)
{
  gsink = x;
  return;
}


