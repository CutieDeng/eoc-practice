
;; Function k1 (k1, funcdef_no=0, decl_uid=4465, cgraph_uid=1, symbol_order=0)

int k1 (int x, int f)
{
  int t;
  int c;
  int D.4558;

  c = 5;
  if (f != 0) goto <D.4554>; else goto <D.4555>;
  <D.4554>:
  c = 5;
  <D.4555>:
  t = x + 3;
  if (t == c) goto <D.4556>; else goto <D.4557>;
  <D.4556>:
  D.4558 = g (1);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4559>;
  <D.4557>:
  D.4558 = 0;
  goto <D.4559>;
  <D.4559>:
  return D.4558;
}



;; Function k2 (k2, funcdef_no=1, decl_uid=4471, cgraph_uid=2, symbol_order=1)

int k2 (int x, int f)
{
  int t;
  int c;
  int D.4564;

  c = 5;
  if (f != 0) goto <D.4560>; else goto <D.4561>;
  <D.4560>:
  c = 5;
  <D.4561>:
  t = -x;
  if (t == c) goto <D.4562>; else goto <D.4563>;
  <D.4562>:
  D.4564 = g (2);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4565>;
  <D.4563>:
  D.4564 = 0;
  goto <D.4565>;
  <D.4565>:
  return D.4564;
}



;; Function k3 (k3, funcdef_no=2, decl_uid=4478, cgraph_uid=3, symbol_order=2)

int k3 (int x, int y, int f)
{
  int t;
  int c;
  int D.4570;

  c = 0;
  if (f != 0) goto <D.4566>; else goto <D.4567>;
  <D.4566>:
  c = 0;
  <D.4567>:
  t = x ^ y;
  if (t == c) goto <D.4568>; else goto <D.4569>;
  <D.4568>:
  D.4570 = g (3);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4571>;
  <D.4569>:
  D.4570 = 0;
  goto <D.4571>;
  <D.4571>:
  return D.4570;
}



;; Function k4 (k4, funcdef_no=3, decl_uid=4485, cgraph_uid=4, symbol_order=3)

int k4 (int x, int y, int f)
{
  int t;
  int c;
  int D.4576;

  c = 0;
  if (f != 0) goto <D.4572>; else goto <D.4573>;
  <D.4572>:
  c = 0;
  <D.4573>:
  t = x - y;
  if (t != c) goto <D.4574>; else goto <D.4575>;
  <D.4574>:
  D.4576 = g (4);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4577>;
  <D.4575>:
  D.4576 = 0;
  goto <D.4577>;
  <D.4577>:
  return D.4576;
}



;; Function k5 (k5, funcdef_no=4, decl_uid=4491, cgraph_uid=5, symbol_order=4)

int k5 (int x, int f)
{
  int t;
  int c;
  int D.4582;

  c = 0;
  if (f != 0) goto <D.4578>; else goto <D.4579>;
  <D.4578>:
  c = 0;
  <D.4579>:
  t = x * 4;
  if (t == c) goto <D.4580>; else goto <D.4581>;
  <D.4580>:
  D.4582 = g (5);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4583>;
  <D.4581>:
  D.4582 = 0;
  goto <D.4583>;
  <D.4583>:
  return D.4582;
}



;; Function k6 (k6, funcdef_no=5, decl_uid=4497, cgraph_uid=6, symbol_order=5)

int k6 (unsigned int x, int f)
{
  unsigned int t;
  unsigned int c;
  int D.4588;

  c = 7;
  if (f != 0) goto <D.4584>; else goto <D.4585>;
  <D.4584>:
  c = 7;
  <D.4585>:
  t = x + 3;
  if (t < c) goto <D.4586>; else goto <D.4587>;
  <D.4586>:
  D.4588 = g (6);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4589>;
  <D.4587>:
  D.4588 = 0;
  goto <D.4589>;
  <D.4589>:
  return D.4588;
}



;; Function k7 (k7, funcdef_no=6, decl_uid=4503, cgraph_uid=7, symbol_order=6)

int k7 (int x, int f)
{
  int t;
  int c;
  int D.4594;

  c = 5;
  if (f != 0) goto <D.4590>; else goto <D.4591>;
  <D.4590>:
  c = 5;
  <D.4591>:
  t = x + 3;
  g (t);
  if (t == c) goto <D.4592>; else goto <D.4593>;
  <D.4592>:
  D.4594 = g (7);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4595>;
  <D.4593>:
  D.4594 = 0;
  goto <D.4595>;
  <D.4595>:
  return D.4594;
}



;; Function k8 (k8, funcdef_no=7, decl_uid=4510, cgraph_uid=8, symbol_order=7)

int k8 (int x, int y, int f)
{
  int t;
  int c;
  int D.4600;

  c = 0;
  if (f != 0) goto <D.4596>; else goto <D.4597>;
  <D.4596>:
  c = 0;
  <D.4597>:
  t = x ^ y;
  g (t);
  if (t == c) goto <D.4598>; else goto <D.4599>;
  <D.4598>:
  D.4600 = g (8);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4601>;
  <D.4599>:
  D.4600 = 0;
  goto <D.4601>;
  <D.4601>:
  return D.4600;
}



;; Function k9 (k9, funcdef_no=8, decl_uid=4516, cgraph_uid=9, symbol_order=8)

int k9 (int x, int f)
{
  int t;
  int c;
  int D.4606;

  c = 5;
  if (f != 0) goto <D.4602>; else goto <D.4603>;
  <D.4602>:
  c = 5;
  <D.4603>:
  t = -x;
  g (t);
  if (t == c) goto <D.4604>; else goto <D.4605>;
  <D.4604>:
  D.4606 = g (9);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4607>;
  <D.4605>:
  D.4606 = 0;
  goto <D.4607>;
  <D.4607>:
  return D.4606;
}



;; Function k10 (k10, funcdef_no=9, decl_uid=4522, cgraph_uid=10, symbol_order=9)

int k10 (unsigned int x, int f)
{
  unsigned int t;
  unsigned int c;
  int D.4612;

  c = 5;
  if (f != 0) goto <D.4608>; else goto <D.4609>;
  <D.4608>:
  c = 5;
  <D.4609>:
  t = -x;
  if (t == c) goto <D.4610>; else goto <D.4611>;
  <D.4610>:
  D.4612 = g (10);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4613>;
  <D.4611>:
  D.4612 = 0;
  goto <D.4613>;
  <D.4613>:
  return D.4612;
}



;; Function k11 (k11, funcdef_no=10, decl_uid=4528, cgraph_uid=11, symbol_order=10)

int k11 (int x, int f)
{
  int t;
  int c;
  int D.4618;

  c = -2147483648;
  if (f != 0) goto <D.4614>; else goto <D.4615>;
  <D.4614>:
  c = -2147483648;
  <D.4615>:
  t = x + 1;
  if (t < c) goto <D.4616>; else goto <D.4617>;
  <D.4616>:
  D.4618 = g (11);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4619>;
  <D.4617>:
  D.4618 = 0;
  goto <D.4619>;
  <D.4619>:
  return D.4618;
}



;; Function k12 (k12, funcdef_no=11, decl_uid=4534, cgraph_uid=12, symbol_order=11)

int k12 (int x, int f)
{
  int t;
  int c;
  int D.4624;

  c = -2147483648;
  if (f != 0) goto <D.4620>; else goto <D.4621>;
  <D.4620>:
  c = -2147483648;
  <D.4621>:
  t = x + 1;
  if (t == c) goto <D.4622>; else goto <D.4623>;
  <D.4622>:
  D.4624 = g (12);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4625>;
  <D.4623>:
  D.4624 = 0;
  goto <D.4625>;
  <D.4625>:
  return D.4624;
}



;; Function k13 (k13, funcdef_no=12, decl_uid=4540, cgraph_uid=13, symbol_order=12)

int k13 (int x, int y)
{
  int t;
  int D.4628;

  t = x - y;
  g (t);
  if (t == 0) goto <D.4626>; else goto <D.4627>;
  <D.4626>:
  D.4628 = g (13);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4629>;
  <D.4627>:
  D.4628 = 0;
  goto <D.4629>;
  <D.4629>:
  return D.4628;
}



;; Function k14 (k14, funcdef_no=13, decl_uid=4545, cgraph_uid=14, symbol_order=13)

int k14 (int x, int y)
{
  int t;
  int D.4632;

  t = x ^ y;
  g (t);
  if (t == 0) goto <D.4630>; else goto <D.4631>;
  <D.4630>:
  D.4632 = g (14);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4633>;
  <D.4631>:
  D.4632 = 0;
  goto <D.4633>;
  <D.4633>:
  return D.4632;
}



;; Function k15 (k15, funcdef_no=14, decl_uid=4550, cgraph_uid=15, symbol_order=14)

int k15 (int x, int y)
{
  int t;
  int D.4636;

  t = x - y;
  if (t != 0) goto <D.4634>; else goto <D.4635>;
  <D.4634>:
  D.4636 = g (15);
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4637>;
  <D.4635>:
  D.4636 = 0;
  goto <D.4637>;
  <D.4637>:
  return D.4636;
}


