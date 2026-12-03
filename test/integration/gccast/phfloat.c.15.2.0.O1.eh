
;; Function p1 (p1, funcdef_no=0, decl_uid=4462, cgraph_uid=1, symbol_order=0)

int p1 (double x)
{
  int D.4515;

  if (x > 0.0) goto <D.4516>; else goto <D.4517>;
  <D.4516>:
  D.4515 = 0;
  goto <D.4518>;
  <D.4517>:
  D.4515 = 2;
  <D.4518>:
  goto <D.4519>;
  <D.4519>:
  return D.4515;
}



;; Function p2 (p2, funcdef_no=1, decl_uid=4465, cgraph_uid=2, symbol_order=1)

int p2 (double x)
{
  int D.4520;

  if (x > 0.0) goto <D.4521>; else goto <D.4522>;
  <D.4521>:
  D.4520 = 2;
  goto <D.4523>;
  <D.4522>:
  D.4520 = 0;
  <D.4523>:
  goto <D.4524>;
  <D.4524>:
  return D.4520;
}



;; Function p3 (p3, funcdef_no=2, decl_uid=4468, cgraph_uid=3, symbol_order=2)

int p3 (double x)
{
  int D.4525;

  _1 = x < 1.0e+0;
  _2 = ~_1;
  D.4525 = (int) _2;
  goto <D.4526>;
  <D.4526>:
  return D.4525;
}



;; Function p4 (p4, funcdef_no=3, decl_uid=4471, cgraph_uid=4, symbol_order=3)

int p4 (double x)
{
  int D.4527;

  _1 = x < 1.0e+0;
  D.4527 = (int) _1;
  goto <D.4528>;
  <D.4528>:
  return D.4527;
}



;; Function p5 (p5, funcdef_no=4, decl_uid=4474, cgraph_uid=5, symbol_order=4)

int p5 (double x)
{
  int D.4529;

  if (x == 3.0e+0) goto <D.4530>; else goto <D.4531>;
  <D.4530>:
  D.4529 = 0;
  goto <D.4532>;
  <D.4531>:
  D.4529 = 8;
  <D.4532>:
  goto <D.4533>;
  <D.4533>:
  return D.4529;
}



;; Function p6 (p6, funcdef_no=5, decl_uid=4478, cgraph_uid=6, symbol_order=5)

int p6 (double x, double y)
{
  int D.4534;

  if (x >= y) goto <D.4535>; else goto <D.4536>;
  <D.4535>:
  D.4534 = 0;
  goto <D.4537>;
  <D.4536>:
  D.4534 = 4;
  <D.4537>:
  goto <D.4538>;
  <D.4538>:
  return D.4534;
}



;; Function p7 (p7, funcdef_no=6, decl_uid=4481, cgraph_uid=7, symbol_order=6)

int p7 (double x)
{
  int D.4539;

  _1 = x == x;
  D.4539 = (int) _1;
  goto <D.4540>;
  <D.4540>:
  return D.4539;
}



;; Function p8 (p8, funcdef_no=7, decl_uid=4484, cgraph_uid=8, symbol_order=7)

int p8 (double x)
{
  int D.4541;

  if (x <= 2.0e+0) goto <D.4542>; else goto <D.4543>;
  <D.4542>:
  D.4541 = -1;
  goto <D.4544>;
  <D.4543>:
  D.4541 = 0;
  <D.4544>:
  goto <D.4545>;
  <D.4545>:
  return D.4541;
}



;; Function p9 (p9, funcdef_no=8, decl_uid=4487, cgraph_uid=9, symbol_order=8)

int p9 (double x)
{
  int r;
  int D.4548;

  r = 0;
  if (x > 0.0) goto <D.4546>; else goto <D.4547>;
  <D.4546>:
  r = 16;
  <D.4547>:
  D.4548 = r;
  goto <D.4549>;
  <D.4549>:
  return D.4548;
}



;; Function p10 (p10, funcdef_no=9, decl_uid=4491, cgraph_uid=10, symbol_order=9)

int p10 (double x)
{
  int r;
  int D.4552;

  r = 3;
  if (x > 0.0) goto <D.4550>; else goto <D.4551>;
  <D.4550>:
  r = 0;
  <D.4551>:
  D.4552 = r;
  goto <D.4553>;
  <D.4553>:
  return D.4552;
}



;; Function p11 (p11, funcdef_no=10, decl_uid=4495, cgraph_uid=11, symbol_order=10)

int p11 (double x)
{
  int r;
  int D.4556;

  r = 1;
  if (x < 1.0e+0) goto <D.4554>; else goto <D.4555>;
  <D.4554>:
  r = 0;
  <D.4555>:
  D.4556 = r;
  goto <D.4557>;
  <D.4557>:
  return D.4556;
}



;; Function p12 (p12, funcdef_no=11, decl_uid=4499, cgraph_uid=12, symbol_order=11)

int p12 (int i)
{
  int r;
  int D.4560;

  r = 4;
  if (i > 3) goto <D.4558>; else goto <D.4559>;
  <D.4558>:
  r = 0;
  <D.4559>:
  D.4560 = r;
  goto <D.4561>;
  <D.4561>:
  return D.4560;
}



;; Function p13 (p13, funcdef_no=12, decl_uid=4503, cgraph_uid=13, symbol_order=12)

int p13 (int i)
{
  int r;
  int D.4564;

  r = 0;
  if (i == 2) goto <D.4562>; else goto <D.4563>;
  <D.4562>:
  r = 8;
  <D.4563>:
  D.4564 = r;
  goto <D.4565>;
  <D.4565>:
  return D.4564;
}



;; Function p14 (p14, funcdef_no=13, decl_uid=4507, cgraph_uid=14, symbol_order=13)

int p14 (int i)
{
  int r;
  int D.4568;

  r = 0;
  if (i <= 4) goto <D.4566>; else goto <D.4567>;
  <D.4566>:
  r = -1;
  <D.4567>:
  D.4568 = r;
  goto <D.4569>;
  <D.4569>:
  return D.4568;
}



;; Function p15 (p15, funcdef_no=14, decl_uid=4511, cgraph_uid=15, symbol_order=14)

int p15 (double x)
{
  int r;
  int D.4572;

  r = -1;
  if (x != 0.0) goto <D.4570>; else goto <D.4571>;
  <D.4570>:
  r = 0;
  <D.4571>:
  D.4572 = r;
  goto <D.4573>;
  <D.4573>:
  return D.4572;
}


