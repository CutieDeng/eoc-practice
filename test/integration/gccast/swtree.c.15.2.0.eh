
;; Function name_of (name_of, funcdef_no=0, decl_uid=4468, cgraph_uid=1, symbol_order=0)

const char * name_of (int t)
{
  const char * D.4516;

  switch (t) <default: <D.4480>, case 1: <D.4470>, case 2: <D.4471>, case 3: <D.4472>, case 4: <D.4473>, case 5: <D.4474>, case 6: <D.4475>, case 7: <D.4476>, case 8: <D.4477>, case 9: <D.4478>, case 10: <D.4479>>
  <D.4470>:
  D.4516 = "one";
  goto <D.4517>;
  <D.4471>:
  D.4516 = "two";
  goto <D.4517>;
  <D.4472>:
  D.4516 = "three";
  goto <D.4517>;
  <D.4473>:
  D.4516 = "four";
  goto <D.4517>;
  <D.4474>:
  D.4516 = "five";
  goto <D.4517>;
  <D.4475>:
  D.4516 = "six";
  goto <D.4517>;
  <D.4476>:
  D.4516 = "seven";
  goto <D.4517>;
  <D.4477>:
  D.4516 = "eight";
  goto <D.4517>;
  <D.4478>:
  D.4516 = "nine";
  goto <D.4517>;
  <D.4479>:
  D.4516 = "ten";
  goto <D.4517>;
  <D.4480>:
  D.4516 = "other";
  goto <D.4517>;
  <D.4517>:
  return D.4516;
}



;; Function f_names (f_names, funcdef_no=1, decl_uid=4483, cgraph_uid=2, symbol_order=1)

void f_names (int n)
{
  int i;

  i = 0;
  goto <D.4489>;
  <D.4488>:
  _1 = next ();
  _2 = name_of (_1);
  use (_2);
  i = i + 1;
  <D.4489>:
  if (i < n) goto <D.4488>; else goto <D.4486>;
  <D.4486>:
  return;
}



;; Function f_sw5 (f_sw5, funcdef_no=2, decl_uid=4491, cgraph_uid=3, symbol_order=2)

int f_sw5 (int x)
{
  int D.4519;

  switch (x) <default: <D.4518>, case 1: <D.4493>, case 3: <D.4494>, case 5: <D.4495>, case 7: <D.4496>, case 9: <D.4497>>
  <D.4493>:
  usei (10);
  goto <D.4498>;
  <D.4494>:
  usei (30);
  goto <D.4498>;
  <D.4495>:
  usei (50);
  goto <D.4498>;
  <D.4496>:
  usei (70);
  goto <D.4498>;
  <D.4497>:
  usei (90);
  goto <D.4498>;
  <D.4498>:
  <D.4518>:
  D.4519 = x;
  goto <D.4520>;
  <D.4520>:
  return D.4519;
}



;; Function f_sw4 (f_sw4, funcdef_no=3, decl_uid=4500, cgraph_uid=4, symbol_order=3)

int f_sw4 (int x)
{
  int D.4521;

  switch (x) <default: <D.4506>, case 2: <D.4502>, case 4: <D.4503>, case 6: <D.4504>, case 8: <D.4505>>
  <D.4502>:
  usei (2);
  goto <D.4507>;
  <D.4503>:
  usei (4);
  goto <D.4507>;
  <D.4504>:
  usei (6);
  goto <D.4507>;
  <D.4505>:
  usei (8);
  goto <D.4507>;
  <D.4506>:
  usei (0);
  goto <D.4507>;
  <D.4507>:
  D.4521 = x;
  goto <D.4522>;
  <D.4522>:
  return D.4521;
}



;; Function f_sw3 (f_sw3, funcdef_no=4, decl_uid=4509, cgraph_uid=5, symbol_order=4)

int f_sw3 (int x)
{
  int D.4524;

  switch (x) <default: <D.4523>, case 3: <D.4511>, case 5: <D.4512>, case 9: <D.4513>>
  <D.4511>:
  usei (3);
  goto <D.4514>;
  <D.4512>:
  usei (5);
  goto <D.4514>;
  <D.4513>:
  usei (9);
  goto <D.4514>;
  <D.4514>:
  <D.4523>:
  D.4524 = x;
  goto <D.4525>;
  <D.4525>:
  return D.4524;
}


