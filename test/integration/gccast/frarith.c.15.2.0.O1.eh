
;; Function a1 (a1, funcdef_no=0, decl_uid=4462, cgraph_uid=1, symbol_order=0)

double a1 (double x)
{
  double y;
  double D.4534;

  y = ABS_EXPR <x>;
  D.4534 = y + 1.0e+0;
  goto <D.4535>;
  <D.4535>:
  return D.4534;
}



;; Function a2 (a2, funcdef_no=1, decl_uid=4466, cgraph_uid=2, symbol_order=1)

double a2 (double x)
{
  double y;
  double D.4536;

  y = ABS_EXPR <x>;
  D.4536 = y - 5.0e-1;
  goto <D.4537>;
  <D.4537>:
  return D.4536;
}



;; Function a3 (a3, funcdef_no=2, decl_uid=4470, cgraph_uid=3, symbol_order=2)

double a3 (double x)
{
  double y;
  double D.4538;

  y = ABS_EXPR <x>;
  D.4538 = y * 3.0e+0;
  goto <D.4539>;
  <D.4539>:
  return D.4538;
}



;; Function a4 (a4, funcdef_no=3, decl_uid=4474, cgraph_uid=4, symbol_order=3)

double a4 (double x)
{
  double y;
  double D.4540;

  y = ABS_EXPR <x>;
  D.4540 = y * 2.5e-1;
  goto <D.4541>;
  <D.4541>:
  return D.4540;
}



;; Function a5 (a5, funcdef_no=4, decl_uid=4478, cgraph_uid=5, symbol_order=4)

double a5 (double x)
{
  double y;
  double D.4542;

  y = ABS_EXPR <x>;
  _1 = y + 1.0e+0;
  D.4542 = 1.0e+0 / _1;
  goto <D.4543>;
  <D.4543>:
  return D.4542;
}



;; Function a6 (a6, funcdef_no=5, decl_uid=4482, cgraph_uid=6, symbol_order=5)

double a6 (double x)
{
  double D.4544;

  D.4544 = x * x;
  goto <D.4545>;
  <D.4545>:
  return D.4544;
}



;; Function a7 (a7, funcdef_no=6, decl_uid=4486, cgraph_uid=7, symbol_order=6)

double a7 (double x, double z)
{
  double w;
  double y;
  double D.4546;

  y = ABS_EXPR <x>;
  w = ABS_EXPR <z>;
  D.4546 = y * w;
  goto <D.4547>;
  <D.4547>:
  return D.4546;
}



;; Function a8 (a8, funcdef_no=7, decl_uid=4492, cgraph_uid=8, symbol_order=7)

double a8 (double x, int c)
{
  double y;
  double D.4551;

  if (c != 0) goto <D.4548>; else goto <D.4549>;
  <D.4548>:
  y = 1.000000000000000055511151231257827021181583404541015625e-1;
  goto <D.4550>;
  <D.4549>:
  y = 2.99999999999999988897769753748434595763683319091796875e-1;
  <D.4550>:
  D.4551 = y + 2.00000000000000011102230246251565404236316680908203125e-1;
  goto <D.4552>;
  <D.4552>:
  return D.4551;
}



;; Function a9 (a9, funcdef_no=8, decl_uid=4496, cgraph_uid=9, symbol_order=8)

float a9 (float x)
{
  float y;
  float D.4553;

  y = ABS_EXPR <x>;
  _1 = y * 1.00000001490116119384765625e-1;
  D.4553 = _1 + 2.0e+0;
  goto <D.4554>;
  <D.4554>:
  return D.4553;
}



;; Function a10 (a10, funcdef_no=9, decl_uid=4501, cgraph_uid=10, symbol_order=9)

double a10 (double x, double z)
{
  double y;
  double D.4555;

  y = ABS_EXPR <x>;
  _1 = ABS_EXPR <z>;
  D.4555 = y - _1;
  goto <D.4556>;
  <D.4556>:
  return D.4555;
}



;; Function a11 (a11, funcdef_no=10, decl_uid=4505, cgraph_uid=11, symbol_order=10)

double a11 (double x)
{
  double y;
  double D.4557;

  _1 = ABS_EXPR <x>;
  y = _1 + 1.0e+0;
  D.4557 = 1.0e+0 / y;
  goto <D.4558>;
  <D.4558>:
  return D.4557;
}



;; Function a12 (a12, funcdef_no=11, decl_uid=4509, cgraph_uid=12, symbol_order=11)

double a12 (int c)
{
  double y;
  double D.4562;

  if (c != 0) goto <D.4559>; else goto <D.4560>;
  <D.4559>:
  y = 1.00000000000000001097906362944045541740492309677311846337e+308;
  goto <D.4561>;
  <D.4560>:
  y = 1.50000000000000001646859544416068312610738464515967769505e+308;
  <D.4561>:
  D.4562 = y * 1.0e+1;
  goto <D.4563>;
  <D.4563>:
  return D.4562;
}



;; Function a13 (a13, funcdef_no=12, decl_uid=4513, cgraph_uid=13, symbol_order=12)

double a13 (int c)
{
  double z;
  double y;
  double D.4570;

  if (c != 0) goto <D.4564>; else goto <D.4565>;
  <D.4564>:
  y = 3.0e+0;
  goto <D.4566>;
  <D.4565>:
  y = 5.0e+0;
  <D.4566>:
  if (c != 0) goto <D.4567>; else goto <D.4568>;
  <D.4567>:
  z = 7.0e+0;
  goto <D.4569>;
  <D.4568>:
  z = 1.1e+1;
  <D.4569>:
  D.4570 = y / z;
  goto <D.4571>;
  <D.4571>:
  return D.4570;
}



;; Function a14 (a14, funcdef_no=13, decl_uid=4518, cgraph_uid=14, symbol_order=13)

double a14 (double x)
{
  double z;
  double y;
  double D.4572;

  y = ABS_EXPR <x>;
  z = y * y;
  D.4572 = z - y;
  goto <D.4573>;
  <D.4573>:
  return D.4572;
}



;; Function a15 (a15, funcdef_no=14, decl_uid=4523, cgraph_uid=15, symbol_order=14)

double a15 (double x)
{
  double D.4574;

  _1 = ABS_EXPR <x>;
  _2 = _1 - 1.0e+0;
  D.4574 = 1.0e+0 / _2;
  goto <D.4575>;
  <D.4575>:
  return D.4574;
}



;; Function a16 (a16, funcdef_no=15, decl_uid=4526, cgraph_uid=16, symbol_order=15)

double a16 (int c)
{
  double y;
  double D.4579;

  if (c != 0) goto <D.4576>; else goto <D.4577>;
  <D.4576>:
  y = 1.00000000000000002505909183520875968569614680770370524992e-300;
  goto <D.4578>;
  <D.4577>:
  y = 2.00000000000000005011818367041751937139229361540741049985e-300;
  <D.4578>:
  D.4579 = y * 9.99999999999999945153271454209571651729503702787392447108e-21;
  goto <D.4580>;
  <D.4580>:
  return D.4579;
}



;; Function a17 (a17, funcdef_no=16, decl_uid=4530, cgraph_uid=17, symbol_order=16)

double a17 (int c)
{
  double y;
  double D.4584;

  if (c != 0) goto <D.4581>; else goto <D.4582>;
  <D.4581>:
  y = -3.0e+0;
  goto <D.4583>;
  <D.4582>:
  y = -2.0e+0;
  <D.4583>:
  D.4584 = y * 9.99988867182683005413375236765280057666881040491393323197e-321;
  goto <D.4585>;
  <D.4585>:
  return D.4584;
}


