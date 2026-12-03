
;; Function c1 (c1, funcdef_no=0, decl_uid=3608, cgraph_uid=1, symbol_order=0)

void c1 (unsigned int a, unsigned int * p)
{
  unsigned int v;
  unsigned int t;
  int k;
  unsigned int prev;

  prev = 2;
  k = 0;
  goto <D.3617>;
  <D.3616>:
  t = a + 4294967292;
  if (t <= 9) goto <D.3740>; else goto <D.3741>;
  <D.3740>:
  v = a;
  goto <D.3742>;
  <D.3741>:
  v = 0;
  <D.3742>:
  _1 = k == 1;
  _2 = prev == 2;
  _3 = _1 & _2;
  if (_3 != 0) goto <D.3743>; else goto <D.3744>;
  <D.3743>:
  g (0);
  <D.3744>:
  prev = v;
  _4 = (long unsigned int) k;
  _5 = _4 * 4;
  _6 = p + _5;
  *_6 = v;
  k = k + 1;
  <D.3617>:
  if (k <= 1) goto <D.3616>; else goto <D.3614>;
  <D.3614>:
  return;
}



;; Function c2 (c2, funcdef_no=1, decl_uid=3620, cgraph_uid=2, symbol_order=1)

void c2 (unsigned int a, unsigned int * p)
{
  unsigned int v;
  unsigned int t;
  int k;
  unsigned int prev;

  prev = 7;
  k = 0;
  goto <D.3629>;
  <D.3628>:
  t = a + 4294967292;
  if (t <= 9) goto <D.3745>; else goto <D.3746>;
  <D.3745>:
  v = 0;
  goto <D.3747>;
  <D.3746>:
  v = a;
  <D.3747>:
  _1 = k == 1;
  _2 = prev == 7;
  _3 = _1 & _2;
  if (_3 != 0) goto <D.3748>; else goto <D.3749>;
  <D.3748>:
  g (0);
  <D.3749>:
  prev = v;
  _4 = (long unsigned int) k;
  _5 = _4 * 4;
  _6 = p + _5;
  *_6 = v;
  k = k + 1;
  <D.3629>:
  if (k <= 1) goto <D.3628>; else goto <D.3626>;
  <D.3626>:
  return;
}



;; Function d1 (d1, funcdef_no=2, decl_uid=3632, cgraph_uid=3, symbol_order=2)

void d1 (unsigned int a, unsigned int * p)
{
  unsigned int v;
  unsigned int t;
  int k;
  int j;
  unsigned int prev;
  unsigned int x;

  x = 0;
  j = 0;
  goto <D.3643>;
  <D.3642>:
  x = x + 1;
  _1 = (sizetype) j;
  _2 = _1 + 8;
  _3 = _2 * 4;
  _4 = p + _3;
  *_4 = x;
  j = j + 1;
  <D.3643>:
  if (j <= 3) goto <D.3642>; else goto <D.3640>;
  <D.3640>:
  prev = 11;
  k = 0;
  goto <D.3647>;
  <D.3646>:
  _5 = a + x;
  t = _5 + 4294967288;
  if (t <= 5) goto <D.3750>; else goto <D.3751>;
  <D.3750>:
  v = a;
  goto <D.3752>;
  <D.3751>:
  v = 0;
  <D.3752>:
  _6 = k == 1;
  _7 = prev == 11;
  _8 = _6 & _7;
  if (_8 != 0) goto <D.3753>; else goto <D.3754>;
  <D.3753>:
  g (0);
  <D.3754>:
  prev = v;
  _9 = (long unsigned int) k;
  _10 = _9 * 4;
  _11 = p + _10;
  *_11 = v;
  k = k + 1;
  <D.3647>:
  if (k <= 1) goto <D.3646>; else goto <D.3644>;
  <D.3644>:
  return;
}



;; Function d2 (d2, funcdef_no=3, decl_uid=3650, cgraph_uid=4, symbol_order=3)

void d2 (unsigned int a, unsigned int * p)
{
  unsigned int v;
  unsigned int t;
  int k;
  int j;
  unsigned int prev;
  unsigned int x;

  x = 0;
  j = 0;
  goto <D.3661>;
  <D.3660>:
  x = x + 1;
  _1 = (sizetype) j;
  _2 = _1 + 8;
  _3 = _2 * 4;
  _4 = p + _3;
  *_4 = x;
  j = j + 1;
  <D.3661>:
  if (j <= 3) goto <D.3660>; else goto <D.3658>;
  <D.3658>:
  prev = 7;
  k = 0;
  goto <D.3665>;
  <D.3664>:
  _5 = a + x;
  t = _5 + 4294967288;
  if (t <= 5) goto <D.3755>; else goto <D.3756>;
  <D.3755>:
  v = 0;
  goto <D.3757>;
  <D.3756>:
  v = a;
  <D.3757>:
  _6 = k == 1;
  _7 = prev == 7;
  _8 = _6 & _7;
  if (_8 != 0) goto <D.3758>; else goto <D.3759>;
  <D.3758>:
  g (0);
  <D.3759>:
  prev = v;
  _9 = (long unsigned int) k;
  _10 = _9 * 4;
  _11 = p + _10;
  *_11 = v;
  k = k + 1;
  <D.3665>:
  if (k <= 1) goto <D.3664>; else goto <D.3662>;
  <D.3662>:
  return;
}



;; Function d3 (d3, funcdef_no=4, decl_uid=3668, cgraph_uid=5, symbol_order=4)

void d3 (unsigned int a, unsigned int * p)
{
  unsigned int v;
  unsigned int t;
  int k;
  int j;
  unsigned int prev;
  unsigned int x;

  x = 0;
  j = 0;
  goto <D.3679>;
  <D.3678>:
  x = x + 1;
  _1 = (sizetype) j;
  _2 = _1 + 8;
  _3 = _2 * 4;
  _4 = p + _3;
  *_4 = x;
  j = j + 1;
  <D.3679>:
  if (j <= 3) goto <D.3678>; else goto <D.3676>;
  <D.3676>:
  prev = 40;
  k = 0;
  goto <D.3683>;
  <D.3682>:
  _5 = a >> x;
  t = x + _5;
  if (t <= 5) goto <D.3760>; else goto <D.3761>;
  <D.3760>:
  v = a;
  goto <D.3762>;
  <D.3761>:
  v = 0;
  <D.3762>:
  _6 = k == 1;
  _7 = prev == 40;
  _8 = _6 & _7;
  if (_8 != 0) goto <D.3763>; else goto <D.3764>;
  <D.3763>:
  g (0);
  <D.3764>:
  prev = v;
  _9 = (long unsigned int) k;
  _10 = _9 * 4;
  _11 = p + _10;
  *_11 = v;
  k = k + 1;
  <D.3683>:
  if (k <= 1) goto <D.3682>; else goto <D.3680>;
  <D.3680>:
  return;
}



;; Function d5 (d5, funcdef_no=5, decl_uid=3687, cgraph_uid=6, symbol_order=5)

void d5 (unsigned int a, unsigned int b, unsigned int * p)
{
  unsigned int v;
  unsigned int t;
  int k;
  int j;
  unsigned int prev;
  unsigned int x;

  x = 0;
  j = 0;
  goto <D.3698>;
  <D.3697>:
  x = x + 1;
  _1 = (sizetype) j;
  _2 = _1 + 8;
  _3 = _2 * 4;
  _4 = p + _3;
  *_4 = x;
  j = j + 1;
  <D.3698>:
  if (j <= 3) goto <D.3697>; else goto <D.3695>;
  <D.3695>:
  prev = 11;
  k = 0;
  goto <D.3702>;
  <D.3701>:
  _5 = a + x;
  t = _5 + 4294967288;
  if (t < b) goto <D.3765>; else goto <D.3766>;
  <D.3765>:
  v = a;
  goto <D.3767>;
  <D.3766>:
  v = 0;
  <D.3767>:
  _6 = k == 1;
  _7 = prev == 11;
  _8 = _6 & _7;
  if (_8 != 0) goto <D.3768>; else goto <D.3769>;
  <D.3768>:
  g (0);
  <D.3769>:
  prev = v;
  _9 = (long unsigned int) k;
  _10 = _9 * 4;
  _11 = p + _10;
  *_11 = v;
  k = k + 1;
  <D.3702>:
  if (k <= 1) goto <D.3701>; else goto <D.3699>;
  <D.3699>:
  return;
}



;; Function d6 (d6, funcdef_no=6, decl_uid=3705, cgraph_uid=7, symbol_order=6)

void d6 (unsigned int a, unsigned int * p)
{
  unsigned int v;
  unsigned int t;
  int k;
  int j;
  unsigned int prev;
  unsigned int x;

  x = 0;
  j = 0;
  goto <D.3716>;
  <D.3715>:
  x = x + 1;
  _1 = (sizetype) j;
  _2 = _1 + 8;
  _3 = _2 * 4;
  _4 = p + _3;
  *_4 = x;
  j = j + 1;
  <D.3716>:
  if (j <= 3) goto <D.3715>; else goto <D.3713>;
  <D.3713>:
  prev = 11;
  k = 0;
  goto <D.3720>;
  <D.3719>:
  _5 = a + x;
  t = _5 + 4294967288;
  if (t <= 5) goto <D.3770>; else goto <D.3771>;
  <D.3770>:
  v = a;
  goto <D.3772>;
  <D.3771>:
  v = a + 20;
  <D.3772>:
  _6 = k == 1;
  _7 = prev == 11;
  _8 = _6 & _7;
  if (_8 != 0) goto <D.3773>; else goto <D.3774>;
  <D.3773>:
  g (0);
  <D.3774>:
  prev = v;
  _9 = (long unsigned int) k;
  _10 = _9 * 4;
  _11 = p + _10;
  *_11 = v;
  k = k + 1;
  <D.3720>:
  if (k <= 1) goto <D.3719>; else goto <D.3717>;
  <D.3717>:
  return;
}



;; Function d7 (d7, funcdef_no=7, decl_uid=3723, cgraph_uid=8, symbol_order=7)

void d7 (int a, int * p)
{
  int v;
  int t;
  int k;
  int j;
  int prev;
  int x;

  x = 0;
  j = 0;
  goto <D.3734>;
  <D.3733>:
  x = x + 1;
  _1 = (sizetype) j;
  _2 = _1 + 8;
  _3 = _2 * 4;
  _4 = p + _3;
  *_4 = x;
  j = j + 1;
  <D.3734>:
  if (j <= 3) goto <D.3733>; else goto <D.3731>;
  <D.3731>:
  prev = 11;
  k = 0;
  goto <D.3738>;
  <D.3737>:
  t = a * x;
  t.0_5 = (unsigned int) t;
  _6 = t.0_5 + 4294967295;
  if (_6 <= 35) goto <D.3775>; else goto <D.3776>;
  <D.3775>:
  v = a;
  goto <D.3777>;
  <D.3776>:
  v = 0;
  <D.3777>:
  _7 = k == 1;
  _8 = prev == 11;
  _9 = _7 & _8;
  if (_9 != 0) goto <D.3778>; else goto <D.3779>;
  <D.3778>:
  g (0);
  <D.3779>:
  prev = v;
  _10 = (long unsigned int) k;
  _11 = _10 * 4;
  _12 = p + _11;
  *_12 = v;
  k = k + 1;
  <D.3738>:
  if (k <= 1) goto <D.3737>; else goto <D.3735>;
  <D.3735>:
  return;
}


