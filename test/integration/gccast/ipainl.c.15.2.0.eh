
;; Function twocall (twocall, funcdef_no=2, decl_uid=4487, cgraph_uid=3, symbol_order=2)

int twocall (int x)
{
  int D.4518;

  sink (x);
  _1 = x + 1;
  sink (_1);
  _2 = x + 2;
  sink (_2);
  D.4518 = x * 7;
  goto <D.4519>;
  <D.4519>:
  return D.4518;
}



;; Function f_ts (f_ts, funcdef_no=5, decl_uid=4502, cgraph_uid=6, symbol_order=5)

char * f_ts (long int a, long int b, long int c)
{
  char z[32];
  char y[32];
  char x[32];
  char * D.4520;

  _1 = mk_ts (&x, a);
  _2 = mk_ts (&y, b);
  _3 = mk_ts (&z, c);
  D.4520 = use (_1, _2, _3);
  goto <D.4522>;
  <D.4522>:
  x = {CLOBBER(eos)};
  y = {CLOBBER(eos)};
  z = {CLOBBER(eos)};
  goto <D.4521>;
  <D.4521>:
  return D.4520;
}



;; Function mk_ts (mk_ts, funcdef_no=0, decl_uid=4474, cgraph_uid=1, symbol_order=0)

char * mk_ts (char * buf, long int ts)
{
  char * D.4526;

  if (ts == -1) goto <D.4523>; else goto <D.4524>;
  <D.4523>:
  sn (buf, 32, "NOPTS");
  goto <D.4525>;
  <D.4524>:
  sn (buf, 32, "%ld", ts);
  <D.4525>:
  D.4526 = buf;
  goto <D.4527>;
  <D.4527>:
  return D.4526;
}



;; Function f_huge (f_huge, funcdef_no=6, decl_uid=4509, cgraph_uid=7, symbol_order=6)

int f_huge (int * p, int n)
{
  int D.4528;

  _1 = huge (p, n);
  _2 = p + 4;
  _3 = huge (_2, n);
  D.4528 = _1 + _3;
  goto <D.4529>;
  <D.4529>:
  return D.4528;
}



;; Function huge (huge, funcdef_no=1, decl_uid=4478, cgraph_uid=2, symbol_order=1)

int huge (int * p, int n)
{
  int i;
  int s;
  int D.4530;

  s = 0;
  i = 0;
  goto <D.4485>;
  <D.4484>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = p + _2;
  _4 = *_3;
  _5 = _4 * 3;
  _6 = (sizetype) i;
  _7 = _6 + 1;
  _8 = _7 * 4;
  _9 = p + _8;
  _10 = *_9;
  _11 = _10 * 5;
  _12 = _5 + _11;
  _13 = (sizetype) i;
  _14 = _13 + 2;
  _15 = _14 * 4;
  _16 = p + _15;
  _17 = *_16;
  _18 = _17 * 7;
  _19 = _12 + _18;
  _20 = (sizetype) i;
  _21 = _20 + 3;
  _22 = _21 * 4;
  _23 = p + _22;
  _24 = *_23;
  _25 = _24 * 11;
  _26 = _19 + _25;
  _27 = (sizetype) i;
  _28 = _27 + 4;
  _29 = _28 * 4;
  _30 = p + _29;
  _31 = *_30;
  _32 = _31 * 13;
  _33 = _26 + _32;
  _34 = (sizetype) i;
  _35 = _34 + 5;
  _36 = _35 * 4;
  _37 = p + _36;
  _38 = *_37;
  _39 = _38 * 17;
  _40 = _33 + _39;
  _41 = (sizetype) i;
  _42 = _41 + 6;
  _43 = _42 * 4;
  _44 = p + _43;
  _45 = *_44;
  _46 = _45 * 19;
  _47 = _40 + _46;
  _48 = (sizetype) i;
  _49 = _48 + 7;
  _50 = _49 * 4;
  _51 = p + _50;
  _52 = *_51;
  _53 = _52 * 23;
  _54 = _47 + _53;
  _55 = (sizetype) i;
  _56 = _55 + 8;
  _57 = _56 * 4;
  _58 = p + _57;
  _59 = *_58;
  _60 = _59 * 29;
  _61 = _54 + _60;
  _62 = (sizetype) i;
  _63 = _62 + 9;
  _64 = _63 * 4;
  _65 = p + _64;
  _66 = *_65;
  _67 = _66 * 31;
  _68 = _61 + _67;
  _69 = (sizetype) i;
  _70 = _69 + 10;
  _71 = _70 * 4;
  _72 = p + _71;
  _73 = *_72;
  _74 = _73 * 37;
  _75 = _68 + _74;
  _76 = (sizetype) i;
  _77 = _76 + 11;
  _78 = _77 * 4;
  _79 = p + _78;
  _80 = *_79;
  _81 = _80 * 41;
  _82 = _75 + _81;
  _83 = (sizetype) i;
  _84 = _83 + 12;
  _85 = _84 * 4;
  _86 = p + _85;
  _87 = *_86;
  _88 = _87 * 43;
  _89 = _82 + _88;
  _90 = (sizetype) i;
  _91 = _90 + 13;
  _92 = _91 * 4;
  _93 = p + _92;
  _94 = *_93;
  _95 = _94 * 47;
  _96 = _89 + _95;
  _97 = (sizetype) i;
  _98 = _97 + 14;
  _99 = _98 * 4;
  _100 = p + _99;
  _101 = *_100;
  _102 = _101 * 53;
  _103 = _96 + _102;
  s = s + _103;
  i = i + 1;
  <D.4485>:
  if (i < n) goto <D.4484>; else goto <D.4482>;
  <D.4482>:
  D.4530 = s;
  goto <D.4531>;
  <D.4531>:
  return D.4530;
}



;; Function f_two (f_two, funcdef_no=7, decl_uid=4512, cgraph_uid=8, symbol_order=7)

int f_two (int x)
{
  int D.4532;

  _1 = twocall (x);
  _2 = x + 1;
  _3 = twocall (_2);
  D.4532 = _1 + _3;
  goto <D.4533>;
  <D.4533>:
  return D.4532;
}



;; Function f_mid (f_mid, funcdef_no=8, decl_uid=4515, cgraph_uid=9, symbol_order=8)

int f_mid (int x)
{
  int D.4534;

  _1 = mid (x);
  gx.0_2 = gx;
  _3 = mid (gx.0_2);
  D.4534 = _1 + _3;
  goto <D.4535>;
  <D.4535>:
  return D.4534;
}



;; Function mid (mid, funcdef_no=4, decl_uid=4493, cgraph_uid=5, symbol_order=4)

int mid (int x)
{
  int D.4536;

  sink (x);
  _1 = x + 1;
  _2 = leaf (_1);
  _3 = x + 2;
  _4 = leaf (_3);
  D.4536 = _2 + _4;
  goto <D.4537>;
  <D.4537>:
  return D.4536;
}



;; Function leaf (leaf, funcdef_no=3, decl_uid=4490, cgraph_uid=4, symbol_order=3)

int leaf (int x)
{
  int D.4538;

  sink (x);
  _1 = x * 2;
  sink (_1);
  D.4538 = x ^ 9;
  goto <D.4539>;
  <D.4539>:
  return D.4538;
}


