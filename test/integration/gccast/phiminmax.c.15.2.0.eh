
;; Function v1 (v1, funcdef_no=0, decl_uid=4463, cgraph_uid=1, symbol_order=0)

int v1 (int a, int b)
{
  int r;
  int D.4574;

  r = b;
  if (a != b) goto <D.4572>; else goto <D.4573>;
  <D.4572>:
  r = a;
  <D.4573>:
  D.4574 = r;
  goto <D.4575>;
  <D.4575>:
  return D.4574;
}



;; Function v2 (v2, funcdef_no=1, decl_uid=4467, cgraph_uid=2, symbol_order=1)

int v2 (int a)
{
  int r;
  int D.4578;

  r = 0;
  if (a != 0) goto <D.4576>; else goto <D.4577>;
  <D.4576>:
  r = a;
  <D.4577>:
  D.4578 = r;
  goto <D.4579>;
  <D.4579>:
  return D.4578;
}



;; Function v3 (v3, funcdef_no=2, decl_uid=4472, cgraph_uid=3, symbol_order=2)

int v3 (int x, int y)
{
  int r;
  int D.4582;

  r = y;
  if (x != 0) goto <D.4580>; else goto <D.4581>;
  <D.4580>:
  r = x + y;
  <D.4581>:
  D.4582 = r;
  goto <D.4583>;
  <D.4583>:
  return D.4582;
}



;; Function v4 (v4, funcdef_no=3, decl_uid=4477, cgraph_uid=4, symbol_order=3)

int v4 (int x, int y)
{
  int r;
  int D.4586;

  r = 0;
  if (x != 0) goto <D.4584>; else goto <D.4585>;
  <D.4584>:
  r = x * y;
  <D.4585>:
  D.4586 = r;
  goto <D.4587>;
  <D.4587>:
  return D.4586;
}



;; Function v5 (v5, funcdef_no=4, decl_uid=4482, cgraph_uid=5, symbol_order=4)

unsigned int v5 (unsigned int x, int y)
{
  unsigned int r;
  unsigned int D.4590;

  r = x;
  if (y != 0) goto <D.4588>; else goto <D.4589>;
  <D.4588>:
  r = x << y;
  <D.4589>:
  D.4590 = r;
  goto <D.4591>;
  <D.4591>:
  return D.4590;
}



;; Function v6 (v6, funcdef_no=5, decl_uid=4486, cgraph_uid=6, symbol_order=5)

int v6 (int a)
{
  int i;
  int D.4594;

  i = 6;
  if (a != 4) goto <D.4592>; else goto <D.4593>;
  <D.4592>:
  i = a;
  <D.4593>:
  _1 = i != 0;
  D.4594 = (int) _1;
  goto <D.4595>;
  <D.4595>:
  return D.4594;
}



;; Function v8 (v8, funcdef_no=6, decl_uid=4490, cgraph_uid=7, symbol_order=6)

int v8 (unsigned int n)
{
  unsigned int u;
  int D.4598;

  u = 4294967295;
  if (n != 0) goto <D.4596>; else goto <D.4597>;
  <D.4596>:
  u = n + 4294967295;
  <D.4597>:
  D.4598 = (int) u;
  goto <D.4599>;
  <D.4599>:
  return D.4598;
}



;; Function m1 (m1, funcdef_no=7, decl_uid=4495, cgraph_uid=8, symbol_order=7)

int m1 (int a, int b)
{
  int r;
  int D.4602;

  r = b;
  if (a < b) goto <D.4600>; else goto <D.4601>;
  <D.4600>:
  r = a;
  <D.4601>:
  D.4602 = r;
  goto <D.4603>;
  <D.4603>:
  return D.4602;
}



;; Function m2 (m2, funcdef_no=8, decl_uid=4500, cgraph_uid=9, symbol_order=8)

int m2 (int a, int b)
{
  int r;
  int D.4606;

  r = b;
  if (a > b) goto <D.4604>; else goto <D.4605>;
  <D.4604>:
  r = a;
  <D.4605>:
  D.4606 = r;
  goto <D.4607>;
  <D.4607>:
  return D.4606;
}



;; Function m3 (m3, funcdef_no=9, decl_uid=4504, cgraph_uid=10, symbol_order=9)

int m3 (int a)
{
  int r;
  int D.4610;

  r = 10;
  if (a <= 9) goto <D.4608>; else goto <D.4609>;
  <D.4608>:
  r = a;
  <D.4609>:
  D.4610 = r;
  goto <D.4611>;
  <D.4611>:
  return D.4610;
}



;; Function m4 (m4, funcdef_no=10, decl_uid=4508, cgraph_uid=11, symbol_order=10)

int m4 (int a)
{
  int r;
  int D.4614;

  r = 9;
  if (a <= 9) goto <D.4612>; else goto <D.4613>;
  <D.4612>:
  r = a;
  <D.4613>:
  D.4614 = r;
  goto <D.4615>;
  <D.4615>:
  return D.4614;
}



;; Function m5 (m5, funcdef_no=11, decl_uid=4512, cgraph_uid=12, symbol_order=11)

unsigned int m5 (unsigned int a)
{
  unsigned int r;
  unsigned int D.4618;

  r = 1;
  if (a != 0) goto <D.4616>; else goto <D.4617>;
  <D.4616>:
  r = a;
  <D.4617>:
  D.4618 = r;
  goto <D.4619>;
  <D.4619>:
  return D.4618;
}



;; Function m6 (m6, funcdef_no=12, decl_uid=4516, cgraph_uid=13, symbol_order=12)

int m6 (int a)
{
  int x;
  int D.4622;

  x = 100;
  if (a <= 100) goto <D.4620>; else goto <D.4621>;
  <D.4620>:
  x = MAX_EXPR <a, 5>;
  <D.4621>:
  D.4622 = x;
  goto <D.4623>;
  <D.4623>:
  return D.4622;
}



;; Function m7 (m7, funcdef_no=13, decl_uid=4521, cgraph_uid=14, symbol_order=13)

int m7 (int a, int b)
{
  int r;
  int D.4626;

  r = a;
  if (a <= b) goto <D.4624>; else goto <D.4625>;
  <D.4624>:
  r = b;
  <D.4625>:
  D.4626 = r;
  goto <D.4627>;
  <D.4627>:
  return D.4626;
}



;; Function m8 (m8, funcdef_no=14, decl_uid=4525, cgraph_uid=15, symbol_order=14)

unsigned int m8 (unsigned int a)
{
  unsigned int r;
  unsigned int D.4630;

  r = a;
  if (a == 0) goto <D.4628>; else goto <D.4629>;
  <D.4628>:
  r = 1;
  <D.4629>:
  D.4630 = r;
  goto <D.4631>;
  <D.4631>:
  return D.4630;
}



;; Function a3 (a3, funcdef_no=15, decl_uid=4529, cgraph_uid=16, symbol_order=15)

int a3 (int a)
{
  int r;
  int D.4634;

  r = -a;
  if (a != 0) goto <D.4632>; else goto <D.4633>;
  <D.4632>:
  r = a;
  <D.4633>:
  D.4634 = r;
  goto <D.4635>;
  <D.4635>:
  return D.4634;
}



;; Function a4 (a4, funcdef_no=16, decl_uid=4533, cgraph_uid=17, symbol_order=16)

int a4 (int x)
{
  int r;
  int D.4638;

  r = 0;
  if (x <= 0) goto <D.4636>; else goto <D.4637>;
  <D.4636>:
  r = -x;
  <D.4637>:
  D.4638 = r;
  goto <D.4639>;
  <D.4639>:
  return D.4638;
}



;; Function n1 (n1, funcdef_no=17, decl_uid=4538, cgraph_uid=18, symbol_order=17)

int n1 (int a, int b)
{
  int r;
  int D.4642;

  r = 0;
  if (a != b) goto <D.4640>; else goto <D.4641>;
  <D.4640>:
  r = a - b;
  <D.4641>:
  D.4642 = r;
  goto <D.4643>;
  <D.4643>:
  return D.4642;
}



;; Function n2 (n2, funcdef_no=18, decl_uid=4543, cgraph_uid=19, symbol_order=18)

int n2 (int a, int b)
{
  int r;
  int D.4646;

  r = a;
  if (a != b) goto <D.4644>; else goto <D.4645>;
  <D.4644>:
  r = a & b;
  <D.4645>:
  D.4646 = r;
  goto <D.4647>;
  <D.4647>:
  return D.4646;
}



;; Function x1 (x1, funcdef_no=19, decl_uid=4549, cgraph_uid=20, symbol_order=19)

int x1 (int a, int b, int c)
{
  int r;
  int D.4651;

  if (a < b) goto <D.4648>; else goto <D.4649>;
  <D.4648>:
  r = MIN_EXPR <c, a>;
  goto <D.4650>;
  <D.4649>:
  r = MIN_EXPR <c, b>;
  <D.4650>:
  D.4651 = r;
  goto <D.4652>;
  <D.4652>:
  return D.4651;
}



;; Function x2 (x2, funcdef_no=20, decl_uid=4553, cgraph_uid=21, symbol_order=20)

int x2 (int a)
{
  int r;
  int D.4655;

  r = 10;
  if (a > 10) goto <D.4653>; else goto <D.4654>;
  <D.4653>:
  r = MIN_EXPR <a, 20>;
  <D.4654>:
  D.4655 = r;
  goto <D.4656>;
  <D.4656>:
  return D.4655;
}



;; Function p1 (p1, funcdef_no=21, decl_uid=4558, cgraph_uid=22, symbol_order=21)

unsigned int p1 (unsigned int x, int y)
{
  unsigned int r;
  unsigned int D.4659;

  r = x;
  if (y != 0) goto <D.4657>; else goto <D.4658>;
  <D.4657>:
  _1 = y & 31;
  r = x << _1;
  <D.4658>:
  D.4659 = r;
  goto <D.4660>;
  <D.4660>:
  return D.4659;
}



;; Function z1 (z1, funcdef_no=22, decl_uid=4564, cgraph_uid=23, symbol_order=22)

int z1 (_Bool f, int x, int y)
{
  int r;
  int D.4663;

  r = y;
  if (f != 0) goto <D.4661>; else goto <D.4662>;
  <D.4661>:
  r = x + y;
  <D.4662>:
  D.4663 = r;
  goto <D.4664>;
  <D.4664>:
  return D.4663;
}



;; Function c1 (c1, funcdef_no=23, decl_uid=4568, cgraph_uid=24, symbol_order=23)

unsigned int c1 (unsigned int a)
{
  unsigned int r;
  unsigned int D.4667;

  r = a;
  if (a > 1) goto <D.4665>; else goto <D.4666>;
  <D.4665>:
  r = 0;
  <D.4666>:
  D.4667 = r;
  goto <D.4668>;
  <D.4668>:
  return D.4667;
}


