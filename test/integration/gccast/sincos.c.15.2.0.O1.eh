
;; Function s1 (s1, funcdef_no=0, decl_uid=4463, cgraph_uid=2, symbol_order=1)

double s1 (double x)
{
  double D.4589;

  _1 = __builtin_sin (x);
  _2 = __builtin_cos (x);
  D.4589 = _1 + _2;
  goto <D.4590>;
  <D.4590>:
  return D.4589;
}



;; Function s2 (s2, funcdef_no=1, decl_uid=4466, cgraph_uid=3, symbol_order=2)

float s2 (float x)
{
  float D.4591;

  _1 = __builtin_sinf (x);
  _2 = __builtin_cosf (x);
  D.4591 = _1 * _2;
  goto <D.4592>;
  <D.4592>:
  return D.4591;
}



;; Function s3 (s3, funcdef_no=2, decl_uid=4470, cgraph_uid=4, symbol_order=3)

double s3 (double x, int c)
{
  double a;
  double D.4595;

  a = __builtin_sin (x);
  if (c != 0) goto <D.4593>; else goto <D.4594>;
  <D.4593>:
  _1 = __builtin_cos (x);
  a = a + _1;
  <D.4594>:
  D.4595 = a;
  goto <D.4596>;
  <D.4596>:
  return D.4595;
}



;; Function s4 (s4, funcdef_no=3, decl_uid=4475, cgraph_uid=5, symbol_order=4)

double s4 (double x, int c)
{
  double a;
  double D.4600;

  a = 0.0;
  if (c != 0) goto <D.4597>; else goto <D.4598>;
  <D.4597>:
  a = __builtin_sin (x);
  goto <D.4599>;
  <D.4598>:
  a = __builtin_cos (x);
  <D.4599>:
  D.4600 = a;
  goto <D.4601>;
  <D.4601>:
  return D.4600;
}



;; Function s5 (s5, funcdef_no=4, decl_uid=4479, cgraph_uid=6, symbol_order=5)

double s5 (double x)
{
  double D.4602;

  _1 = __builtin_sin (x);
  _2 = _1 * 2.0e+0;
  _3 = __builtin_cos (x);
  D.4602 = _2 + _3;
  goto <D.4603>;
  <D.4603>:
  return D.4602;
}



;; Function s6 (s6, funcdef_no=5, decl_uid=4482, cgraph_uid=7, symbol_order=6)

double s6 (double y)
{
  double x;
  double D.4604;

  x = y * 2.0e+0;
  _1 = __builtin_cos (x);
  _2 = __builtin_sin (x);
  D.4604 = _1 - _2;
  goto <D.4605>;
  <D.4605>:
  return D.4604;
}



;; Function s7 (s7, funcdef_no=6, decl_uid=4486, cgraph_uid=8, symbol_order=7)

double s7 (double x)
{
  double a;
  double D.4606;

  a = __builtin_sin (x);
  g = a;
  _1 = __builtin_cos (x);
  D.4606 = a + _1;
  goto <D.4607>;
  <D.4607>:
  return D.4606;
}



;; Function s8 (s8, funcdef_no=7, decl_uid=4490, cgraph_uid=9, symbol_order=8)

long double s8 (long double x)
{
  long double D.4608;

  _1 = __builtin_sinl (x);
  _2 = __builtin_cosl (x);
  D.4608 = _1 / _2;
  goto <D.4609>;
  <D.4609>:
  return D.4608;
}



;; Function s9 (s9, funcdef_no=8, decl_uid=4494, cgraph_uid=10, symbol_order=9)

double s9 (double x, int c)
{
  double D.4612;

  if (c != 0) goto <D.4610>; else goto <D.4611>;
  <D.4610>:
  _1 = __builtin_sin (x);
  _2 = __builtin_cos (x);
  D.4612 = _1 * _2;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4613>;
  <D.4611>:
  D.4612 = 0.0;
  goto <D.4613>;
  <D.4613>:
  return D.4612;
}



;; Function s10 (s10, funcdef_no=9, decl_uid=4499, cgraph_uid=11, symbol_order=10)

double s10 (double a, double b, int c)
{
  double x;
  double D.4617;

  if (c != 0) goto <D.4614>; else goto <D.4615>;
  <D.4614>:
  x = a;
  goto <D.4616>;
  <D.4615>:
  x = b;
  <D.4616>:
  _1 = __builtin_sin (x);
  _2 = __builtin_cos (x);
  D.4617 = _1 - _2;
  goto <D.4618>;
  <D.4618>:
  return D.4617;
}



;; Function s11 (s11, funcdef_no=10, decl_uid=4503, cgraph_uid=12, symbol_order=11)

double s11 (double x)
{
  double D.4619;

  _1 = __builtin_sin (x);
  _2 = __builtin_sin (x);
  D.4619 = _1 * _2;
  goto <D.4620>;
  <D.4620>:
  return D.4619;
}



;; Function s12 (s12, funcdef_no=11, decl_uid=4507, cgraph_uid=13, symbol_order=12)

double s12 (double x, int c)
{
  double r;
  double D.4624;

  r = __builtin_cos (x);
  if (c != 0) goto <D.4621>; else goto <D.4622>;
  <D.4621>:
  _1 = __builtin_sin (x);
  r = r * _1;
  goto <D.4623>;
  <D.4622>:
  _2 = __builtin_sin (x);
  r = r - _2;
  <D.4623>:
  D.4624 = r;
  goto <D.4625>;
  <D.4625>:
  return D.4624;
}



;; Function s13 (s13, funcdef_no=12, decl_uid=4512, cgraph_uid=14, symbol_order=13)

double s13 (double x, int c)
{
  double r;
  double D.4628;

  r = 1.0e+0;
  if (c != 0) goto <D.4626>; else goto <D.4627>;
  <D.4626>:
  r = __builtin_sin (x);
  <D.4627>:
  _1 = __builtin_cos (x);
  D.4628 = r + _1;
  goto <D.4629>;
  <D.4629>:
  return D.4628;
}



;; Function s14 (s14, funcdef_no=13, decl_uid=4517, cgraph_uid=15, symbol_order=14)

double s14 (float f, double * a)
{
  double t;
  int n;
  double D.4630;

  n = 0;
  goto <D.4524>;
  <D.4523>:
  t = (double) f;
  _1 = (long unsigned int) n;
  _2 = _1 * 8;
  _3 = a + _2;
  *_3 = t;
  n = n + 1;
  <D.4524>:
  if (n <= 1) goto <D.4523>; else goto <D.4521>;
  <D.4521>:
  _4 = (double) f;
  _5 = __builtin_sin (_4);
  _6 = (double) f;
  _7 = __builtin_cos (_6);
  D.4630 = _5 + _7;
  goto <D.4631>;
  <D.4631>:
  return D.4630;
}



;; Function s15 (s15, funcdef_no=14, decl_uid=4527, cgraph_uid=16, symbol_order=15)

double s15 (float f, double * a)
{
  double t;
  int n;
  double D.4632;

  n = 0;
  goto <D.4534>;
  <D.4533>:
  t = (double) f;
  _1 = (long unsigned int) n;
  _2 = _1 * 8;
  _3 = a + _2;
  *_3 = t;
  n = n + 1;
  <D.4534>:
  if (n <= 1) goto <D.4533>; else goto <D.4531>;
  <D.4531>:
  _4 = (double) f;
  D.4632 = __builtin_sin (_4);
  goto <D.4633>;
  <D.4633>:
  return D.4632;
}



;; Function s16 (s16, funcdef_no=15, decl_uid=4538, cgraph_uid=17, symbol_order=16)

double s16 (float f, double * a, int c)
{
  double t;
  int n;
  double D.4636;

  n = 0;
  goto <D.4545>;
  <D.4544>:
  t = (double) f;
  _1 = (long unsigned int) n;
  _2 = _1 * 8;
  _3 = a + _2;
  *_3 = t;
  n = n + 1;
  <D.4545>:
  if (n <= 1) goto <D.4544>; else goto <D.4542>;
  <D.4542>:
  if (c != 0) goto <D.4634>; else goto <D.4635>;
  <D.4634>:
  _4 = (double) f;
  D.4636 = __builtin_cos (_4);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4637>;
  <D.4635>:
  _5 = (double) f;
  D.4636 = __builtin_sin (_5);
  goto <D.4637>;
  <D.4637>:
  return D.4636;
}



;; Function s17 (s17, funcdef_no=16, decl_uid=4549, cgraph_uid=18, symbol_order=17)

double s17 (float f, double * a, int c)
{
  double t;
  int n;
  double s;
  double D.4640;

  s = 0.0;
  if (c != 0) goto <D.4638>; else goto <D.4639>;
  <D.4638>:
  _1 = (double) f;
  s = __builtin_sin (_1);
  <D.4639>:
  n = 0;
  goto <D.4557>;
  <D.4556>:
  t = (double) f;
  _2 = (long unsigned int) n;
  _3 = _2 * 8;
  _4 = a + _3;
  *_4 = t;
  n = n + 1;
  <D.4557>:
  if (n <= 1) goto <D.4556>; else goto <D.4554>;
  <D.4554>:
  _5 = (double) f;
  _6 = __builtin_cos (_5);
  D.4640 = s + _6;
  goto <D.4641>;
  <D.4641>:
  return D.4640;
}



;; Function s18 (s18, funcdef_no=17, decl_uid=4560, cgraph_uid=19, symbol_order=18)

double s18 (float f, double * a)
{
  double t;
  int n;
  double D.4644;

  n = 0;
  goto <D.4567>;
  <D.4566>:
  t = (double) f;
  _1 = (long unsigned int) n;
  _2 = _1 * 8;
  _3 = a + _2;
  _4 = *_3;
  if (t > _4) goto <D.4642>; else goto <D.4643>;
  <D.4642>:
  _5 = (long unsigned int) n;
  _6 = _5 * 8;
  _7 = a + _6;
  *_7 = t;
  <D.4643>:
  n = n + 1;
  <D.4567>:
  if (n <= 1) goto <D.4566>; else goto <D.4564>;
  <D.4564>:
  _8 = (double) f;
  _9 = __builtin_sin (_8);
  _10 = (double) f;
  _11 = __builtin_cos (_10);
  D.4644 = _9 * _11;
  goto <D.4645>;
  <D.4645>:
  return D.4644;
}



;; Function s19 (s19, funcdef_no=18, decl_uid=4570, cgraph_uid=20, symbol_order=19)

double s19 (float f, double * a)
{
  double t;
  int n;
  double D.4646;

  n = 0;
  goto <D.4577>;
  <D.4576>:
  t = (double) f;
  _1 = (long unsigned int) n;
  _2 = _1 * 8;
  _3 = a + _2;
  *_3 = t;
  n = n + 1;
  <D.4577>:
  if (n <= 2) goto <D.4576>; else goto <D.4574>;
  <D.4574>:
  _4 = (double) f;
  D.4646 = __builtin_cos (_4);
  goto <D.4647>;
  <D.4647>:
  return D.4646;
}



;; Function s20 (s20, funcdef_no=19, decl_uid=4580, cgraph_uid=21, symbol_order=20)

double s20 (int i, double * a)
{
  double t;
  int n;
  double D.4648;

  n = 0;
  goto <D.4587>;
  <D.4586>:
  t = (double) i;
  _1 = (long unsigned int) n;
  _2 = _1 * 8;
  _3 = a + _2;
  *_3 = t;
  n = n + 1;
  <D.4587>:
  if (n <= 1) goto <D.4586>; else goto <D.4584>;
  <D.4584>:
  _4 = (double) i;
  _5 = __builtin_sin (_4);
  _6 = (double) i;
  _7 = __builtin_cos (_6);
  D.4648 = _5 + _7;
  goto <D.4649>;
  <D.4649>:
  return D.4648;
}


