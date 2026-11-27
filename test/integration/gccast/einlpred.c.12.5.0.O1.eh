
;; Function all3 (all3, funcdef_no=2, decl_uid=3621, cgraph_uid=3, symbol_order=2)

void all3 ()
{
  _1 = mix (3, 4, 5);
  out (_1);
  return;
}



;; Function mix (mix, funcdef_no=0, decl_uid=3609, cgraph_uid=1, symbol_order=0)

int mix (int a, int b, int c)
{
  int v;
  int u;
  int t;
  int D.3638;

  _1 = a >> 3;
  _2 = b << 2;
  t = _1 ^ _2;
  _3 = c * 5;
  _4 = a & 7;
  u = _3 + _4;
  _5 = t | u;
  _6 = b >> 1;
  v = _5 - _6;
  _7 = c << 3;
  _8 = v ^ _7;
  _9 = a - c;
  D.3638 = _8 + _9;
  goto <D.3639>;
  <D.3639>:
  return D.3638;
}



;; Function none (none, funcdef_no=3, decl_uid=3626, cgraph_uid=4, symbol_order=3)

void none (int x, int y, int z)
{
  _1 = mix (x, y, z);
  out (_1);
  return;
}



;; Function some (some, funcdef_no=4, decl_uid=3629, cgraph_uid=5, symbol_order=4)

void some (int x)
{
  _1 = mix (x, 4, 5);
  out (_1);
  return;
}



;; Function pk1 (pk1, funcdef_no=5, decl_uid=3632, cgraph_uid=6, symbol_order=5)

void pk1 ()
{
  _1 = pick (1, 2);
  out (_1);
  return;
}



;; Function pick (pick, funcdef_no=1, decl_uid=3616, cgraph_uid=2, symbol_order=1)

int pick (int a, int b)
{
  int w;
  int r;
  int D.3643;

  if (a != 0) goto <D.3640>; else goto <D.3641>;
  <D.3640>:
  r = b + 1;
  goto <D.3642>;
  <D.3641>:
  r = b + -1;
  <D.3642>:
  _1 = r * 3;
  _2 = r >> 2;
  _3 = _1 ^ _2;
  _4 = r << 5;
  _5 = r & 9;
  _6 = _4 | _5;
  _7 = _3 + _6;
  _8 = r ^ 77;
  w = _7 - _8;
  _9 = w * r;
  _10 = w >> r;
  _11 = _9 ^ _10;
  _12 = r + -11;
  D.3643 = _11 ^ _12;
  goto <D.3644>;
  <D.3644>:
  return D.3643;
}



;; Function pk2 (pk2, funcdef_no=6, decl_uid=3635, cgraph_uid=7, symbol_order=6)

void pk2 (int x)
{
  _1 = pick (x, 2);
  out (_1);
  return;
}


