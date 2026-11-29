
;; Function g1 (g1, funcdef_no=0, decl_uid=3605, cgraph_uid=1, symbol_order=0)

int g1 (int x)
{
  int y;
  int D.3639;

  y = x & 32767;
  D.3639 = y / 4;
  goto <D.3640>;
  <D.3640>:
  return D.3639;
}



;; Function g2 (g2, funcdef_no=1, decl_uid=3609, cgraph_uid=2, symbol_order=1)

int g2 (int x)
{
  int y;
  int D.3641;

  y = x & 255;
  D.3641 = y % 8;
  goto <D.3642>;
  <D.3642>:
  return D.3641;
}



;; Function g3 (g3, funcdef_no=2, decl_uid=3613, cgraph_uid=3, symbol_order=2)

int g3 (unsigned char c)
{
  int y;
  int D.3643;

  y = (int) c;
  D.3643 = ABS_EXPR <y>;
  goto <D.3644>;
  <D.3644>:
  return D.3643;
}



;; Function g4 (g4, funcdef_no=3, decl_uid=3617, cgraph_uid=4, symbol_order=3)

int g4 (int x)
{
  int y;
  int D.3645;

  y = x & 65535;
  _1 = y < 0;
  D.3645 = (int) _1;
  goto <D.3646>;
  <D.3646>:
  return D.3645;
}



;; Function g5 (g5, funcdef_no=4, decl_uid=3622, cgraph_uid=5, symbol_order=4)

int g5 (int a, int b)
{
  int y;
  int D.3647;

  _1 = a & 255;
  _2 = b & 255;
  y = _1 * _2;
  D.3647 = y / 2;
  goto <D.3648>;
  <D.3648>:
  return D.3647;
}



;; Function g6 (g6, funcdef_no=5, decl_uid=3626, cgraph_uid=6, symbol_order=5)

int g6 (int x)
{
  int y;
  int D.3649;

  x.0_1 = (unsigned int) x;
  y = __builtin_popcount (x.0_1);
  D.3649 = y % 4;
  goto <D.3650>;
  <D.3650>:
  return D.3649;
}



;; Function g7 (g7, funcdef_no=6, decl_uid=3631, cgraph_uid=7, symbol_order=6)

int g7 (int c, int a)
{
  int y;
  int D.3655;
  int iftmp.1;

  if (c != 0) goto <D.3652>; else goto <D.3653>;
  <D.3652>:
  iftmp.1 = a & 7;
  goto <D.3654>;
  <D.3653>:
  iftmp.1 = 5;
  <D.3654>:
  y = iftmp.1;
  D.3655 = y / 2;
  goto <D.3656>;
  <D.3656>:
  return D.3655;
}



;; Function g8 (g8, funcdef_no=7, decl_uid=3635, cgraph_uid=8, symbol_order=7)

int g8 (int x)
{
  int y;
  int D.3657;

  y = x >> 1;
  D.3657 = y / 4;
  goto <D.3658>;
  <D.3658>:
  return D.3657;
}


