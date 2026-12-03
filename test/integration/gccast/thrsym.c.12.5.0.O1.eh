
;; Function t2 (t2, funcdef_no=0, decl_uid=3613, cgraph_uid=1, symbol_order=0)

void t2 (int a, int b, int k)
{
  if (a < b) goto <D.3706>; else goto <D.3707>;
  <D.3706>:
  h (0);
  if (k != 0) goto <D.3708>; else goto <D.3709>;
  <D.3708>:
  h (1);
  <D.3709>:
  if (b <= a) goto <D.3710>; else goto <D.3711>;
  <D.3710>:
  g1 ();
  <D.3711>:
  h (k);
  <D.3707>:
  return;
}



;; Function t3 (t3, funcdef_no=1, decl_uid=3618, cgraph_uid=2, symbol_order=1)

void t3 (int a, int b, int k)
{
  if (a == b) goto <D.3712>; else goto <D.3713>;
  <D.3712>:
  if (k != 0) goto <D.3714>; else goto <D.3715>;
  <D.3714>:
  h (1);
  goto <D.3716>;
  <D.3715>:
  h (2);
  <D.3716>:
  if (a != b) goto <D.3717>; else goto <D.3718>;
  <D.3717>:
  g1 ();
  <D.3718>:
  h (3);
  <D.3713>:
  return;
}



;; Function t4 (t4, funcdef_no=2, decl_uid=3623, cgraph_uid=3, symbol_order=2)

void t4 (int a, int b, int k)
{
  int x;
  int iftmp.0;

  if (k != 0) goto <D.3720>; else goto <D.3721>;
  <D.3720>:
  iftmp.0 = a;
  goto <D.3722>;
  <D.3721>:
  iftmp.0 = b;
  <D.3722>:
  x = iftmp.0;
  h (0);
  if (a < b) goto <D.3723>; else goto <D.3724>;
  <D.3723>:
  if (x <= b) goto <D.3725>; else goto <D.3726>;
  <D.3725>:
  g1 ();
  <D.3726>:
  <D.3724>:
  h (x);
  return;
}



;; Function t5 (t5, funcdef_no=3, decl_uid=3628, cgraph_uid=4, symbol_order=3)

void t5 (unsigned int a, int k)
{
  unsigned int b;

  b = a + 1;
  b.1_1 = (int) b;
  h (b.1_1);
  if (k != 0) goto <D.3727>; else goto <D.3728>;
  <D.3727>:
  h (1);
  <D.3728>:
  _2 = a <= 49;
  _3 = b <= a;
  _4 = _2 & _3;
  if (_4 != 0) goto <D.3729>; else goto <D.3730>;
  <D.3729>:
  g1 ();
  <D.3730>:
  return;
}



;; Function t6 (t6, funcdef_no=4, decl_uid=3634, cgraph_uid=5, symbol_order=4)

void t6 (int a, int b, int k)
{
  int d;

  if (a < b) goto <D.3731>; else goto <D.3732>;
  <D.3731>:
  d = b - a;
  h (d);
  if (k != 0) goto <D.3733>; else goto <D.3734>;
  <D.3733>:
  h (1);
  <D.3734>:
  if (d > 0) goto <D.3735>; else goto <D.3736>;
  <D.3735>:
  g1 ();
  goto <D.3737>;
  <D.3736>:
  g2 ();
  <D.3737>:
  <D.3732>:
  return;
}



;; Function t7 (t7, funcdef_no=5, decl_uid=3641, cgraph_uid=6, symbol_order=5)

void t7 (int a, int b, int c, int k)
{
  if (a == c) goto <D.3738>; else goto <D.3739>;
  <D.3738>:
  h (0);
  if (b == c) goto <D.3740>; else goto <D.3741>;
  <D.3740>:
  if (k != 0) goto <D.3742>; else goto <D.3743>;
  <D.3742>:
  h (1);
  <D.3743>:
  if (a != b) goto <D.3744>; else goto <D.3745>;
  <D.3744>:
  g1 ();
  <D.3745>:
  <D.3741>:
  <D.3739>:
  return;
}



;; Function u2 (u2, funcdef_no=6, decl_uid=3645, cgraph_uid=7, symbol_order=6)

void u2 (int a, int b)
{
  int x;

  if (b <= 9) goto <D.3746>; else goto <D.3747>;
  <D.3746>:
  h (0);
  x = 0;
  if (a < b) goto <D.3748>; else goto <D.3749>;
  <D.3748>:
  h (1);
  x = 1;
  <D.3749>:
  if (a <= 19) goto <D.3750>; else goto <D.3751>;
  <D.3750>:
  g1 ();
  <D.3751>:
  h (x);
  <D.3747>:
  return;
}



;; Function t1 (t1, funcdef_no=7, decl_uid=3651, cgraph_uid=8, symbol_order=7)

void t1 (int a, int b, int c)
{
  int x;

  if (b < c) goto <D.3752>; else goto <D.3753>;
  <D.3752>:
  h (0);
  x = 0;
  if (a < b) goto <D.3754>; else goto <D.3755>;
  <D.3754>:
  h (1);
  x = 1;
  <D.3755>:
  if (a < c) goto <D.3756>; else goto <D.3757>;
  <D.3756>:
  g1 ();
  <D.3757>:
  h (x);
  <D.3753>:
  return;
}



;; Function u1 (u1, funcdef_no=8, decl_uid=3657, cgraph_uid=9, symbol_order=8)

void u1 (int a, int b, int c)
{
  int x;

  if (b < c) goto <D.3758>; else goto <D.3759>;
  <D.3758>:
  h (0);
  x = 0;
  if (a < b) goto <D.3760>; else goto <D.3761>;
  <D.3760>:
  h (1);
  x = 1;
  <D.3761>:
  if (a >= c) goto <D.3762>; else goto <D.3763>;
  <D.3762>:
  g1 ();
  <D.3763>:
  h (x);
  <D.3759>:
  return;
}



;; Function u3 (u3, funcdef_no=9, decl_uid=3663, cgraph_uid=10, symbol_order=9)

void u3 (int a, int b, int c)
{
  int x;

  if (b == c) goto <D.3764>; else goto <D.3765>;
  <D.3764>:
  h (0);
  x = 0;
  if (a == b) goto <D.3766>; else goto <D.3767>;
  <D.3766>:
  h (1);
  x = 1;
  <D.3767>:
  if (a != c) goto <D.3768>; else goto <D.3769>;
  <D.3768>:
  g1 ();
  <D.3769>:
  h (x);
  <D.3765>:
  return;
}



;; Function u4 (u4, funcdef_no=10, decl_uid=3669, cgraph_uid=11, symbol_order=10)

void u4 (unsigned int a, unsigned int b, unsigned int c)
{
  unsigned int x;

  if (b < c) goto <D.3770>; else goto <D.3771>;
  <D.3770>:
  h (0);
  x = 0;
  if (a < b) goto <D.3772>; else goto <D.3773>;
  <D.3772>:
  h (1);
  x = 1;
  <D.3773>:
  if (a < c) goto <D.3774>; else goto <D.3775>;
  <D.3774>:
  g1 ();
  <D.3775>:
  x.2_1 = (int) x;
  h (x.2_1);
  <D.3771>:
  return;
}



;; Function u5 (u5, funcdef_no=11, decl_uid=3674, cgraph_uid=12, symbol_order=11)

void u5 (int a, int b)
{
  int d;
  int x;

  x = 0;
  if (a < b) goto <D.3776>; else goto <D.3777>;
  <D.3776>:
  h (1);
  x = 1;
  <D.3777>:
  d = b - a;
  if (d > 0) goto <D.3778>; else goto <D.3779>;
  <D.3778>:
  g1 ();
  <D.3779>:
  h (x);
  return;
}



;; Function v1 (v1, funcdef_no=12, decl_uid=3682, cgraph_uid=13, symbol_order=12)

void v1 (int a, int b, int c, int k)
{
  int x;

  if (a < b) goto <D.3780>; else goto <D.3781>;
  <D.3780>:
  if (k != 0) goto <D.3782>; else goto <D.3783>;
  <D.3782>:
  h (1);
  x = a;
  goto <D.3784>;
  <D.3783>:
  h (2);
  x = c;
  <D.3784>:
  if (x < b) goto <D.3785>; else goto <D.3786>;
  <D.3785>:
  g1 ();
  <D.3786>:
  h (x);
  <D.3781>:
  return;
}



;; Function v2 (v2, funcdef_no=13, decl_uid=3688, cgraph_uid=14, symbol_order=13)

void v2 (int a, int b, int k)
{
  int x;
  _Bool c;

  c = a < b;
  h (k);
  x = 0;
  if (c != 0) goto <D.3787>; else goto <D.3788>;
  <D.3787>:
  h (1);
  x = 1;
  <D.3788>:
  if (a >= b) goto <D.3789>; else goto <D.3790>;
  <D.3789>:
  g1 ();
  <D.3790>:
  h (x);
  return;
}



;; Function v3 (v3, funcdef_no=14, decl_uid=3694, cgraph_uid=15, symbol_order=14)

void v3 (int a, int k)
{
  int d;
  int x;

  x = 0;
  if (k != 0) goto <D.3791>; else goto <D.3792>;
  <D.3791>:
  h (1);
  x = 1;
  <D.3792>:
  d = a + 1;
  h (d);
  if (d > a) goto <D.3793>; else goto <D.3794>;
  <D.3793>:
  g1 ();
  <D.3794>:
  h (x);
  return;
}



;; Function v4 (v4, funcdef_no=15, decl_uid=3701, cgraph_uid=16, symbol_order=15)

void v4 (int a, int b, int k)
{
  int y;
  int x;

  if (k != 0) goto <D.3795>; else goto <D.3796>;
  <D.3795>:
  h (1);
  x = a;
  y = a;
  goto <D.3797>;
  <D.3796>:
  h (2);
  x = a;
  y = b;
  <D.3797>:
  if (x == y) goto <D.3798>; else goto <D.3799>;
  <D.3798>:
  g1 ();
  <D.3799>:
  _1 = x + y;
  h (_1);
  return;
}


