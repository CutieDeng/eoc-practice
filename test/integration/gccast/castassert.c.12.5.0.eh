
;; Function w1 (w1, funcdef_no=0, decl_uid=3611, cgraph_uid=1, symbol_order=0)

void w1 (int x)
{
  unsigned char c;

  c = (unsigned char) x;
  _1 = (int) c;
  h (_1);
  if (x >= 0) goto <D.3671>; else goto <D.3672>;
  <D.3671>:
  if (x <= 9) goto <D.3673>; else goto <D.3674>;
  <D.3673>:
  h (1);
  if (c > 20) goto <D.3675>; else goto <D.3676>;
  <D.3675>:
  g1 ();
  <D.3676>:
  <D.3674>:
  <D.3672>:
  return;
}



;; Function w2 (w2, funcdef_no=1, decl_uid=3615, cgraph_uid=2, symbol_order=1)

void w2 (unsigned int x)
{
  unsigned char c;
  unsigned int m;

  m = x & 255;
  c = (unsigned char) x;
  m.0_1 = (int) m;
  h (m.0_1);
  _2 = (int) c;
  h (_2);
  if (x <= 9) goto <D.3677>; else goto <D.3678>;
  <D.3677>:
  h (1);
  if (m > 20) goto <D.3679>; else goto <D.3681>;
  <D.3681>:
  if (c > 20) goto <D.3679>; else goto <D.3680>;
  <D.3679>:
  g1 ();
  <D.3680>:
  <D.3678>:
  return;
}



;; Function w4 (w4, funcdef_no=2, decl_uid=3621, cgraph_uid=3, symbol_order=2)

void w4 (unsigned int x, int k)
{
  short unsigned int s;

  s = (short unsigned int) x;
  _1 = (int) s;
  h (_1);
  if (k != 0) goto <D.3682>; else goto <D.3683>;
  <D.3682>:
  h (2);
  <D.3683>:
  if (x <= 99) goto <D.3684>; else goto <D.3685>;
  <D.3684>:
  h (3);
  if (s > 199) goto <D.3686>; else goto <D.3687>;
  <D.3686>:
  g1 ();
  <D.3687>:
  <D.3685>:
  return;
}



;; Function w6 (w6, funcdef_no=3, decl_uid=3626, cgraph_uid=4, symbol_order=3)

void w6 (unsigned int x, int k)
{
  unsigned int m;

  m = x & 65535;
  m.1_1 = (int) m;
  h (m.1_1);
  if (k != 0) goto <D.3688>; else goto <D.3689>;
  <D.3688>:
  h (1);
  <D.3689>:
  if (x <= 299) goto <D.3690>; else goto <D.3691>;
  <D.3690>:
  h (2);
  if (m > 400) goto <D.3692>; else goto <D.3693>;
  <D.3692>:
  g1 ();
  <D.3693>:
  <D.3691>:
  return;
}



;; Function z3 (z3, funcdef_no=4, decl_uid=3630, cgraph_uid=5, symbol_order=4)

void z3 (int i)
{
  signed char c;
  long int l;

  l = (long int) i;
  c = (signed char) i;
  _1 = (int) l;
  h (_1);
  _2 = (int) c;
  h (_2);
  if (l >= 0) goto <D.3694>; else goto <D.3695>;
  <D.3694>:
  if (l <= 9) goto <D.3696>; else goto <D.3697>;
  <D.3696>:
  h (1);
  if (c > 20) goto <D.3698>; else goto <D.3699>;
  <D.3698>:
  g1 ();
  <D.3699>:
  <D.3697>:
  <D.3695>:
  return;
}



;; Function a1 (a1, funcdef_no=5, decl_uid=3635, cgraph_uid=6, symbol_order=5)

void a1 (int x)
{
  if (x > 3) goto <D.3700>; else goto <D.3701>;
  <D.3700>:
  if (x <= 9) goto <D.3702>; else goto <D.3703>;
  <D.3702>:
  h (1);
  if (x > 12) goto <D.3704>; else goto <D.3705>;
  <D.3704>:
  g1 ();
  <D.3705>:
  <D.3703>:
  <D.3701>:
  return;
}



;; Function a2 (a2, funcdef_no=6, decl_uid=3638, cgraph_uid=7, symbol_order=6)

void a2 (int x)
{
  int y;

  y = x + 3;
  h (y);
  if (x == 7) goto <D.3706>; else goto <D.3707>;
  <D.3706>:
  h (1);
  if (y != 10) goto <D.3708>; else goto <D.3709>;
  <D.3708>:
  g1 ();
  <D.3709>:
  <D.3707>:
  return;
}



;; Function a3 (a3, funcdef_no=7, decl_uid=3642, cgraph_uid=8, symbol_order=7)

void a3 (int x)
{
  int y;

  y = x + -2;
  h (y);
  if (y == 5) goto <D.3710>; else goto <D.3711>;
  <D.3710>:
  h (1);
  if (x != 7) goto <D.3712>; else goto <D.3713>;
  <D.3712>:
  g1 ();
  <D.3713>:
  <D.3711>:
  return;
}



;; Function a4 (a4, funcdef_no=8, decl_uid=3646, cgraph_uid=9, symbol_order=8)

void a4 (unsigned int u)
{
  int i;

  i = (int) u;
  h (i);
  if (i < 0) goto <D.3714>; else goto <D.3715>;
  <D.3714>:
  h (1);
  if (u <= 99) goto <D.3716>; else goto <D.3717>;
  <D.3716>:
  g1 ();
  <D.3717>:
  <D.3715>:
  return;
}



;; Function a5 (a5, funcdef_no=9, decl_uid=3650, cgraph_uid=10, symbol_order=9)

void a5 (unsigned char c)
{
  int i;

  i = (int) c;
  h (i);
  if (i <= 9) goto <D.3718>; else goto <D.3719>;
  <D.3718>:
  h (1);
  if (c > 30) goto <D.3720>; else goto <D.3721>;
  <D.3720>:
  g1 ();
  <D.3721>:
  <D.3719>:
  return;
}



;; Function a6 (a6, funcdef_no=10, decl_uid=3655, cgraph_uid=11, symbol_order=10)

void a6 (int x, int y)
{
  _Bool q;
  _Bool p;

  p = x > 5;
  q = y <= 2;
  _1 = (int) p;
  h (_1);
  _2 = (int) p;
  _3 = (int) q;
  _4 = _2 & _3;
  if (_4 != 0) goto <D.3722>; else goto <D.3723>;
  <D.3722>:
  h (1);
  if (x <= 1) goto <D.3724>; else goto <D.3726>;
  <D.3726>:
  if (y > 7) goto <D.3724>; else goto <D.3725>;
  <D.3724>:
  g1 ();
  <D.3725>:
  <D.3723>:
  return;
}



;; Function a7 (a7, funcdef_no=11, decl_uid=3661, cgraph_uid=12, symbol_order=11)

void a7 (int x, int y)
{
  _Bool q;
  _Bool p;

  p = x > 5;
  q = y <= 2;
  _1 = (int) q;
  h (_1);
  _2 = p | q;
  _3 = ~_2;
  if (_3 != 0) goto <D.3727>; else goto <D.3728>;
  <D.3727>:
  h (1);
  if (x > 10) goto <D.3729>; else goto <D.3730>;
  <D.3729>:
  g1 ();
  <D.3730>:
  <D.3728>:
  return;
}



;; Function a8 (a8, funcdef_no=12, decl_uid=3667, cgraph_uid=13, symbol_order=12)

void a8 (unsigned int a, int k)
{
  unsigned int b;

  b = a + 1;
  b.2_1 = (int) b;
  h (b.2_1);
  if (b < a) goto <D.3731>; else goto <D.3732>;
  <D.3731>:
  h (1);
  if (a != 4294967295) goto <D.3733>; else goto <D.3734>;
  <D.3733>:
  g1 ();
  <D.3734>:
  <D.3732>:
  return;
}


