
;; Function f1 (f1, funcdef_no=0, decl_uid=4468, cgraph_uid=1, symbol_order=0)

void f1 (int x)
{
  int t;

  _1 = x * x;
  t = _1 + 1;
  h (t);
  if (t <= 0) goto <D.4605>; else goto <D.4606>;
  <D.4605>:
  g1 ();
  <D.4606>:
  return;
}



;; Function f2 (f2, funcdef_no=1, decl_uid=4472, cgraph_uid=2, symbol_order=1)

void f2 (int x)
{
  int t;

  t = x + 5;
  h (t);
  if (t == 3) goto <D.4607>; else goto <D.4608>;
  <D.4607>:
  g1 ();
  <D.4608>:
  return;
}



;; Function f3 (f3, funcdef_no=2, decl_uid=4476, cgraph_uid=3, symbol_order=2)

void f3 (int x)
{
  int t;

  t = x & 240;
  h (t);
  if (t == 15) goto <D.4609>; else goto <D.4610>;
  <D.4609>:
  g1 ();
  <D.4610>:
  return;
}



;; Function f4 (f4, funcdef_no=3, decl_uid=4480, cgraph_uid=4, symbol_order=3)

void f4 (int x)
{
  int t;

  t = x | 1;
  h (t);
  if (t == 0) goto <D.4611>; else goto <D.4612>;
  <D.4611>:
  g1 ();
  <D.4612>:
  return;
}



;; Function f5 (f5, funcdef_no=4, decl_uid=4484, cgraph_uid=5, symbol_order=4)

void f5 (unsigned char c)
{
  int t;

  t = (int) c;
  h (t);
  if (t > 300) goto <D.4613>; else goto <D.4614>;
  <D.4613>:
  g1 ();
  <D.4614>:
  return;
}



;; Function f6 (f6, funcdef_no=5, decl_uid=4488, cgraph_uid=6, symbol_order=5)

void f6 (int x)
{
  int t;

  t = -x;
  h (t);
  if (t == 5) goto <D.4615>; else goto <D.4616>;
  <D.4615>:
  g1 ();
  <D.4616>:
  return;
}



;; Function f7 (f7, funcdef_no=6, decl_uid=4492, cgraph_uid=7, symbol_order=6)

void f7 (int x)
{
  int t;

  t = ~x;
  h (t);
  if (t == 5) goto <D.4617>; else goto <D.4618>;
  <D.4617>:
  g1 ();
  <D.4618>:
  return;
}



;; Function f8 (f8, funcdef_no=7, decl_uid=4497, cgraph_uid=8, symbol_order=7)

void f8 (int x, int y)
{
  int t;

  t = x - y;
  h (t);
  if (t == 0) goto <D.4619>; else goto <D.4620>;
  <D.4619>:
  g1 ();
  <D.4620>:
  return;
}



;; Function f9 (f9, funcdef_no=8, decl_uid=4501, cgraph_uid=9, symbol_order=8)

void f9 (int x)
{
  int t;

  t = x >> 31;
  h (t);
  if (t > 1) goto <D.4621>; else goto <D.4622>;
  <D.4621>:
  g1 ();
  <D.4622>:
  return;
}



;; Function f10 (f10, funcdef_no=9, decl_uid=4505, cgraph_uid=10, symbol_order=9)

void f10 (int x)
{
  int t;

  t = x * 4;
  h (t);
  if (t == 3) goto <D.4623>; else goto <D.4624>;
  <D.4623>:
  g1 ();
  <D.4624>:
  return;
}



;; Function f11 (f11, funcdef_no=10, decl_uid=4509, cgraph_uid=11, symbol_order=10)

void f11 (int x)
{
  int t;

  t = x % 4;
  h (t);
  if (t > 3) goto <D.4625>; else goto <D.4626>;
  <D.4625>:
  g1 ();
  <D.4626>:
  return;
}



;; Function f12 (f12, funcdef_no=11, decl_uid=4513, cgraph_uid=12, symbol_order=11)

void f12 (unsigned int x)
{
  unsigned int t;

  t = x >> 4;
  hu (t);
  if (t > 268435456) goto <D.4627>; else goto <D.4628>;
  <D.4627>:
  g1 ();
  <D.4628>:
  return;
}



;; Function f13 (f13, funcdef_no=12, decl_uid=4517, cgraph_uid=13, symbol_order=12)

void f13 (int x)
{
  short int s;

  s = (short int) x;
  _1 = (int) s;
  h (_1);
  if (0 != 0) goto <D.4629>; else goto <D.4630>;
  <D.4629>:
  g1 ();
  <D.4630>:
  return;
}



;; Function f14 (f14, funcdef_no=13, decl_uid=4521, cgraph_uid=14, symbol_order=13)

void f14 (int x)
{
  int t;

  t = x + 1;
  h (t);
  if (t > x) goto <D.4631>; else goto <D.4632>;
  <D.4631>:
  h (3);
  goto <D.4633>;
  <D.4632>:
  g1 ();
  <D.4633>:
  return;
}



;; Function f15 (f15, funcdef_no=14, decl_uid=4525, cgraph_uid=15, symbol_order=14)

void f15 (int x)
{
  int t;

  t = x ^ 5;
  h (t);
  if (t == 5) goto <D.4634>; else goto <D.4635>;
  <D.4634>:
  g1 ();
  <D.4635>:
  return;
}



;; Function f16 (f16, funcdef_no=15, decl_uid=4529, cgraph_uid=16, symbol_order=15)

void f16 (int x)
{
  int t;

  t = MAX_EXPR <x, 10>;
  h (t);
  if (t <= 4) goto <D.4636>; else goto <D.4637>;
  <D.4636>:
  g1 ();
  <D.4637>:
  return;
}



;; Function f17 (f17, funcdef_no=16, decl_uid=4533, cgraph_uid=17, symbol_order=16)

void f17 (int x)
{
  int t;

  t = ABS_EXPR <x>;
  h (t);
  if (t == -1) goto <D.4638>; else goto <D.4639>;
  <D.4638>:
  g1 ();
  <D.4639>:
  return;
}



;; Function k1 (k1, funcdef_no=17, decl_uid=4537, cgraph_uid=18, symbol_order=17)

void k1 (int x)
{
  int t;

  t = x + 5;
  if (t > 10) goto <D.4640>; else goto <D.4641>;
  <D.4640>:
  h (1);
  <D.4641>:
  return;
}



;; Function k2 (k2, funcdef_no=18, decl_uid=4542, cgraph_uid=19, symbol_order=18)

void k2 (int a, int b)
{
  int t;

  t = a - b;
  if (t != 0) goto <D.4642>; else goto <D.4643>;
  <D.4642>:
  h (2);
  <D.4643>:
  return;
}



;; Function k3 (k3, funcdef_no=19, decl_uid=4546, cgraph_uid=20, symbol_order=19)

void k3 (int x)
{
  int t;

  t = x * 2;
  if (t == 6) goto <D.4644>; else goto <D.4645>;
  <D.4644>:
  h (3);
  <D.4645>:
  return;
}



;; Function k4 (k4, funcdef_no=20, decl_uid=4550, cgraph_uid=21, symbol_order=20)

void k4 (int x)
{
  int t;

  t = ~x;
  if (t <= 4) goto <D.4646>; else goto <D.4647>;
  <D.4646>:
  h (4);
  <D.4647>:
  return;
}



;; Function k5 (k5, funcdef_no=21, decl_uid=4554, cgraph_uid=22, symbol_order=21)

void k5 (int x)
{
  int t;

  t = -x;
  if (t > 3) goto <D.4648>; else goto <D.4649>;
  <D.4648>:
  h (5);
  <D.4649>:
  return;
}



;; Function k6 (k6, funcdef_no=22, decl_uid=4558, cgraph_uid=23, symbol_order=22)

void k6 (int x)
{
  long int t;

  t = (long int) x;
  if (t > 5) goto <D.4650>; else goto <D.4651>;
  <D.4650>:
  h (6);
  <D.4651>:
  return;
}



;; Function k7 (k7, funcdef_no=23, decl_uid=4562, cgraph_uid=24, symbol_order=23)

void k7 (unsigned int x)
{
  unsigned int t;

  t = x >> 2;
  if (t == 0) goto <D.4652>; else goto <D.4653>;
  <D.4652>:
  h (7);
  <D.4653>:
  return;
}



;; Function k8 (k8, funcdef_no=24, decl_uid=4567, cgraph_uid=25, symbol_order=24)

void k8 (int x, int y)
{
  int t;

  t = x ^ y;
  if (t == 0) goto <D.4654>; else goto <D.4655>;
  <D.4654>:
  h (8);
  <D.4655>:
  return;
}



;; Function k9 (k9, funcdef_no=25, decl_uid=4571, cgraph_uid=26, symbol_order=25)

void k9 (unsigned char c)
{
  int t;

  t = (int) c;
  if (t <= 299) goto <D.4656>; else goto <D.4657>;
  <D.4656>:
  h (9);
  <D.4657>:
  return;
}



;; Function k10 (k10, funcdef_no=26, decl_uid=4575, cgraph_uid=27, symbol_order=26)

void k10 (int x)
{
  int t;

  t = x & 8;
  if (t != 0) goto <D.4658>; else goto <D.4659>;
  <D.4658>:
  h (10);
  <D.4659>:
  return;
}



;; Function k11 (k11, funcdef_no=27, decl_uid=4579, cgraph_uid=28, symbol_order=27)

void k11 (unsigned int x)
{
  unsigned int t;

  t = x + 4294967295;
  if (t <= 8) goto <D.4660>; else goto <D.4661>;
  <D.4660>:
  h (11);
  <D.4661>:
  return;
}



;; Function k12 (k12, funcdef_no=28, decl_uid=4583, cgraph_uid=29, symbol_order=28)

void k12 (int x)
{
  int t;

  t = x + -7;
  if (t >= 0) goto <D.4662>; else goto <D.4663>;
  <D.4662>:
  h (12);
  <D.4663>:
  return;
}



;; Function k13 (k13, funcdef_no=29, decl_uid=4587, cgraph_uid=30, symbol_order=29)

void k13 (short int s)
{
  int t;

  t = (int) s;
  if (t == 70000) goto <D.4664>; else goto <D.4665>;
  <D.4664>:
  h (13);
  <D.4665>:
  return;
}



;; Function k14 (k14, funcdef_no=30, decl_uid=4591, cgraph_uid=31, symbol_order=30)

void k14 (int x)
{
  int t;
  _Bool b;

  b = x > 3;
  t = (int) b;
  if (t != 0) goto <D.4666>; else goto <D.4667>;
  <D.4666>:
  h (14);
  <D.4667>:
  return;
}



;; Function k15 (k15, funcdef_no=31, decl_uid=4597, cgraph_uid=32, symbol_order=31)

void k15 (int x, int y)
{
  int t;

  t = x + y;
  if (t == x) goto <D.4668>; else goto <D.4669>;
  <D.4668>:
  h (15);
  <D.4669>:
  return;
}



;; Function k16 (k16, funcdef_no=32, decl_uid=4601, cgraph_uid=33, symbol_order=32)

void k16 (unsigned int x)
{
  unsigned int t;

  t = x * 4;
  if (t == 8) goto <D.4670>; else goto <D.4671>;
  <D.4670>:
  h (16);
  <D.4671>:
  return;
}


