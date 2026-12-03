
;; Function e1 (e1, funcdef_no=0, decl_uid=3614, cgraph_uid=1, symbol_order=0)

void e1 (int x)
{
  int t;

  t = x * x;
  h (t);
  if (t < 0) goto <D.3688>; else goto <D.3689>;
  <D.3688>:
  g1 ();
  <D.3689>:
  return;
}



;; Function e1b (e1b, funcdef_no=1, decl_uid=3618, cgraph_uid=2, symbol_order=1)

void e1b (int x)
{
  int t;

  t = x * x;
  h (t);
  if (t > 5) goto <D.3690>; else goto <D.3691>;
  <D.3690>:
  h (1);
  if (t < 0) goto <D.3692>; else goto <D.3693>;
  <D.3692>:
  g1 ();
  <D.3693>:
  <D.3691>:
  return;
}



;; Function e4 (e4, funcdef_no=2, decl_uid=3622, cgraph_uid=3, symbol_order=2)

void e4 (struct S * s)
{
  int * p;

  p = &s->f;
  hp (p);
  if (p == 0B) goto <D.3694>; else goto <D.3695>;
  <D.3694>:
  g1 ();
  <D.3695>:
  return;
}



;; Function e6 (e6, funcdef_no=3, decl_uid=3626, cgraph_uid=4, symbol_order=3)

void e6 (unsigned int x)
{
  int t;

  if (x <= 15) goto <D.3696>; else goto <D.3697>;
  <D.3696>:
  t = __builtin_popcount (x);
  h (t);
  if (t > 4) goto <D.3698>; else goto <D.3699>;
  <D.3698>:
  g1 ();
  <D.3699>:
  <D.3697>:
  return;
}



;; Function e8 (e8, funcdef_no=4, decl_uid=3630, cgraph_uid=5, symbol_order=4)

void e8 (_Bool * p)
{
  int t;

  _1 = *p;
  t = (int) _1;
  h (t);
  if (t > 1) goto <D.3700>; else goto <D.3701>;
  <D.3700>:
  g1 ();
  <D.3701>:
  return;
}



;; Function e13 (e13, funcdef_no=5, decl_uid=3635, cgraph_uid=6, symbol_order=5)

void e13 (int x, int y)
{
  int t;

  if (x >= 0) goto <D.3702>; else goto <D.3703>;
  <D.3702>:
  if (y > 0) goto <D.3704>; else goto <D.3705>;
  <D.3704>:
  t = x / y;
  h (t);
  if (t < 0) goto <D.3706>; else goto <D.3707>;
  <D.3706>:
  g1 ();
  <D.3707>:
  <D.3705>:
  <D.3703>:
  return;
}



;; Function e14 (e14, funcdef_no=6, decl_uid=3639, cgraph_uid=7, symbol_order=6)

void e14 (int x)
{
  int t;

  t = ABS_EXPR <x>;
  h (t);
  if (t < 0) goto <D.3708>; else goto <D.3709>;
  <D.3708>:
  g1 ();
  <D.3709>:
  return;
}



;; Function e15 (e15, funcdef_no=7, decl_uid=3644, cgraph_uid=8, symbol_order=7)

void e15 (int x, int c)
{
  int t;

  t = x * x;
  h (t);
  if (c != 0) goto <D.3710>; else goto <D.3711>;
  <D.3710>:
  h (2);
  <D.3711>:
  if (t < 0) goto <D.3712>; else goto <D.3713>;
  <D.3712>:
  g1 ();
  <D.3713>:
  return;
}



;; Function e16 (e16, funcdef_no=8, decl_uid=3650, cgraph_uid=9, symbol_order=8)

void e16 (int x, int y, int c)
{
  int u;
  int t;

  t = x * x;
  u = t + 4;
  h (u);
  if (c != 0) goto <D.3714>; else goto <D.3715>;
  <D.3714>:
  h (2);
  <D.3715>:
  if (u < 0) goto <D.3716>; else goto <D.3717>;
  <D.3716>:
  g1 ();
  <D.3717>:
  return;
}



;; Function e17 (e17, funcdef_no=9, decl_uid=3656, cgraph_uid=10, symbol_order=9)

void e17 (int x, int y)
{
  int t;

  t = x * y;
  h (t);
  if (t < 0) goto <D.3718>; else goto <D.3719>;
  <D.3718>:
  g1 ();
  <D.3719>:
  return;
}



;; Function e18 (e18, funcdef_no=10, decl_uid=3661, cgraph_uid=11, symbol_order=10)

void e18 (int x, int y)
{
  int t;

  t = x * x;
  h (t);
  if (y < 0) goto <D.3720>; else goto <D.3721>;
  <D.3720>:
  h (1);
  if (t < y) goto <D.3722>; else goto <D.3723>;
  <D.3722>:
  g1 ();
  <D.3723>:
  <D.3721>:
  return;
}



;; Function e19 (e19, funcdef_no=11, decl_uid=3665, cgraph_uid=12, symbol_order=11)

void e19 (int x)
{
  int t;

  _1 = x & 255;
  _2 = x & 255;
  t = _1 * _2;
  h (t);
  if (t > 65025) goto <D.3724>; else goto <D.3725>;
  <D.3724>:
  g1 ();
  <D.3725>:
  return;
}



;; Function e20 (e20, funcdef_no=12, decl_uid=3669, cgraph_uid=13, symbol_order=12)

void e20 (int x)
{
  int t;

  t = x * x;
  h (t);
  if (t == -1) goto <D.3726>; else goto <D.3727>;
  <D.3726>:
  g1 ();
  <D.3727>:
  return;
}



;; Function e21 (e21, funcdef_no=13, decl_uid=3673, cgraph_uid=14, symbol_order=13)

void e21 (int x)
{
  int t;

  t = ABS_EXPR <x>;
  h (t);
  if (t >= 0) goto <D.3728>; else goto <D.3729>;
  <D.3728>:
  h (3);
  goto <D.3730>;
  <D.3729>:
  g1 ();
  <D.3730>:
  return;
}



;; Function e22 (e22, funcdef_no=14, decl_uid=3679, cgraph_uid=15, symbol_order=14)

void e22 (int x, int y, int c)
{
  int t;

  t = x * x;
  h (t);
  if (c != 0) goto <D.3731>; else goto <D.3732>;
  <D.3731>:
  h (2);
  <D.3732>:
  if (y < -3) goto <D.3733>; else goto <D.3734>;
  <D.3733>:
  h (1);
  if (t <= y) goto <D.3735>; else goto <D.3736>;
  <D.3735>:
  g1 ();
  <D.3736>:
  <D.3734>:
  return;
}



;; Function e23 (e23, funcdef_no=15, decl_uid=3684, cgraph_uid=16, symbol_order=15)

void e23 (int x, int y)
{
  int t;

  _1 = x & 32767;
  _2 = y & 32767;
  t = _1 * _2;
  h (t);
  if (y < 0) goto <D.3737>; else goto <D.3738>;
  <D.3737>:
  h (1);
  if (t < y) goto <D.3739>; else goto <D.3740>;
  <D.3739>:
  g1 ();
  <D.3740>:
  <D.3738>:
  return;
}


