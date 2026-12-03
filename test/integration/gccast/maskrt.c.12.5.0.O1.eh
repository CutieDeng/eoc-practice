
;; Function m1 (m1, funcdef_no=0, decl_uid=3611, cgraph_uid=1, symbol_order=0)

void m1 (unsigned int x)
{
  unsigned int t;

  t = x & 240;
  t.0_1 = (int) t;
  h (t.0_1);
  if (t == 48) goto <D.3676>; else goto <D.3677>;
  <D.3676>:
  h (1);
  if (x <= 47) goto <D.3678>; else goto <D.3679>;
  <D.3678>:
  g1 ();
  <D.3679>:
  <D.3677>:
  return;
}



;; Function m2 (m2, funcdef_no=1, decl_uid=3615, cgraph_uid=2, symbol_order=1)

void m2 (unsigned int x)
{
  unsigned int t;

  t = x >> 4;
  t.1_1 = (int) t;
  h (t.1_1);
  if (t == 3) goto <D.3680>; else goto <D.3681>;
  <D.3680>:
  h (1);
  if (x > 63) goto <D.3682>; else goto <D.3683>;
  <D.3682>:
  g1 ();
  <D.3683>:
  <D.3681>:
  return;
}



;; Function m3 (m3, funcdef_no=2, decl_uid=3619, cgraph_uid=3, symbol_order=2)

void m3 (unsigned int x)
{
  unsigned char c;

  c = (unsigned char) x;
  _1 = (int) c;
  h (_1);
  if (c > 200) goto <D.3684>; else goto <D.3685>;
  <D.3684>:
  h (1);
  if (x <= 199) goto <D.3686>; else goto <D.3687>;
  <D.3686>:
  g1 ();
  <D.3687>:
  <D.3685>:
  return;
}



;; Function m4 (m4, funcdef_no=3, decl_uid=3623, cgraph_uid=4, symbol_order=3)

void m4 (unsigned int x)
{
  unsigned int t;

  t = x & 7;
  t.2_1 = (int) t;
  h (t.2_1);
  if (t != 0) goto <D.3688>; else goto <D.3689>;
  <D.3688>:
  h (1);
  if (x == 0) goto <D.3690>; else goto <D.3691>;
  <D.3690>:
  g1 ();
  <D.3691>:
  <D.3689>:
  return;
}



;; Function m5 (m5, funcdef_no=4, decl_uid=3627, cgraph_uid=5, symbol_order=4)

void m5 (unsigned int x)
{
  unsigned int t;

  t = x & 65280;
  t.3_1 = (int) t;
  h (t.3_1);
  if (t != 0) goto <D.3692>; else goto <D.3693>;
  <D.3692>:
  h (1);
  if (x <= 255) goto <D.3694>; else goto <D.3695>;
  <D.3694>:
  g1 ();
  <D.3695>:
  <D.3693>:
  return;
}



;; Function m6 (m6, funcdef_no=5, decl_uid=3631, cgraph_uid=6, symbol_order=5)

void m6 (unsigned int x)
{
  unsigned int t;

  t = x >> 3;
  t.4_1 = (int) t;
  h (t.4_1);
  if (t <= 4) goto <D.3696>; else goto <D.3697>;
  <D.3696>:
  h (1);
  if (x > 39) goto <D.3698>; else goto <D.3699>;
  <D.3698>:
  g1 ();
  <D.3699>:
  <D.3697>:
  return;
}



;; Function m7 (m7, funcdef_no=6, decl_uid=3635, cgraph_uid=7, symbol_order=6)

void m7 (unsigned int x)
{
  unsigned int t;

  t = x & 4294967280;
  t.5_1 = (int) t;
  h (t.5_1);
  if (t == 32) goto <D.3700>; else goto <D.3701>;
  <D.3700>:
  h (1);
  if (x > 47) goto <D.3702>; else goto <D.3703>;
  <D.3702>:
  g1 ();
  <D.3703>:
  <D.3701>:
  return;
}



;; Function m8 (m8, funcdef_no=7, decl_uid=3639, cgraph_uid=8, symbol_order=7)

void m8 (unsigned int x)
{
  unsigned int t;

  t = x & 15;
  t.6_1 = (int) t;
  h (t.6_1);
  if (t <= 3) goto <D.3704>; else goto <D.3705>;
  <D.3704>:
  h (1);
  if (t > 5) goto <D.3706>; else goto <D.3707>;
  <D.3706>:
  g1 ();
  <D.3707>:
  <D.3705>:
  return;
}



;; Function m9 (m9, funcdef_no=8, decl_uid=3643, cgraph_uid=9, symbol_order=8)

void m9 (unsigned int x)
{
  unsigned int t;

  t = x >> 4;
  t.7_1 = (int) t;
  h (t.7_1);
  if (t <= 2) goto <D.3708>; else goto <D.3709>;
  <D.3708>:
  h (1);
  if (x > 47) goto <D.3710>; else goto <D.3711>;
  <D.3710>:
  g1 ();
  <D.3711>:
  <D.3709>:
  return;
}



;; Function m10 (m10, funcdef_no=9, decl_uid=3647, cgraph_uid=10, symbol_order=9)

void m10 (int x)
{
  int t;

  t = x >> 2;
  h (t);
  if (t > 5) goto <D.3712>; else goto <D.3713>;
  <D.3712>:
  h (1);
  if (x <= 23) goto <D.3714>; else goto <D.3715>;
  <D.3714>:
  g1 ();
  <D.3715>:
  <D.3713>:
  return;
}



;; Function m11 (m11, funcdef_no=10, decl_uid=3651, cgraph_uid=11, symbol_order=10)

void m11 (unsigned int x)
{
  unsigned int t;

  t = x & 240;
  t.8_1 = (int) t;
  h (t.8_1);
  if (t > 63) goto <D.3716>; else goto <D.3717>;
  <D.3716>:
  h (1);
  if (x <= 63) goto <D.3718>; else goto <D.3719>;
  <D.3718>:
  g1 ();
  <D.3719>:
  <D.3717>:
  return;
}



;; Function m12 (m12, funcdef_no=11, decl_uid=3655, cgraph_uid=12, symbol_order=11)

void m12 (int x)
{
  unsigned int t;
  unsigned int y;

  y = (unsigned int) x;
  y.9_1 = (int) y;
  h (y.9_1);
  t = y & 240;
  t.10_2 = (int) t;
  h (t.10_2);
  if (t == 48) goto <D.3720>; else goto <D.3721>;
  <D.3720>:
  h (1);
  if (x == 5) goto <D.3722>; else goto <D.3723>;
  <D.3722>:
  g1 ();
  <D.3723>:
  <D.3721>:
  return;
}



;; Function m13 (m13, funcdef_no=12, decl_uid=3660, cgraph_uid=13, symbol_order=12)

void m13 (unsigned int x)
{
  short unsigned int s;

  s = (short unsigned int) x;
  _1 = (int) s;
  h (_1);
  if (s <= 99) goto <D.3724>; else goto <D.3725>;
  <D.3724>:
  h (1);
  if (x == 200) goto <D.3726>; else goto <D.3727>;
  <D.3726>:
  g1 ();
  <D.3727>:
  <D.3725>:
  return;
}



;; Function m14 (m14, funcdef_no=13, decl_uid=3664, cgraph_uid=14, symbol_order=13)

void m14 (unsigned int x)
{
  unsigned int t;

  t = x & 4294967280;
  t.11_1 = (int) t;
  h (t.11_1);
  if (t != 0) goto <D.3728>; else goto <D.3729>;
  <D.3728>:
  h (1);
  if (x <= 15) goto <D.3730>; else goto <D.3731>;
  <D.3730>:
  g1 ();
  <D.3731>:
  <D.3729>:
  return;
}



;; Function m15 (m15, funcdef_no=14, decl_uid=3668, cgraph_uid=15, symbol_order=14)

void m15 (int x)
{
  int t;

  t = x & 240;
  h (t);
  if (t <= 63) goto <D.3732>; else goto <D.3733>;
  <D.3732>:
  h (1);
  if (x == 80) goto <D.3734>; else goto <D.3735>;
  <D.3734>:
  g1 ();
  <D.3735>:
  <D.3733>:
  return;
}



;; Function m16 (m16, funcdef_no=15, decl_uid=3672, cgraph_uid=16, symbol_order=15)

void m16 (unsigned int x)
{
  unsigned int t;

  t = x >> 4;
  t.12_1 = (int) t;
  h (t.12_1);
  if (t != 3) goto <D.3736>; else goto <D.3737>;
  <D.3736>:
  h (1);
  if (x == 53) goto <D.3738>; else goto <D.3739>;
  <D.3738>:
  g1 ();
  <D.3739>:
  <D.3737>:
  return;
}


