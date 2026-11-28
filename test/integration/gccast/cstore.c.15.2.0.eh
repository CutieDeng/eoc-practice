
;; Function f (f, funcdef_no=0, decl_uid=4467, cgraph_uid=1, symbol_order=0)

int f (int n)
{
  struct 
  {
    const char * d;
    unsigned char r;
  } os[2];
  int s;
  int i;
  int D.4518;
  int D.4515;

  s = 0;
  os = *lC2;
  if (n < 0) goto <D.4513>; else goto <D.4514>;
  <D.4513>:
  D.4515 = 0;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4520>;
  <D.4514>:
  force.0_1 = force;
  if (force.0_1 != 0) goto <D.4516>; else goto <D.4517>;
  <D.4516>:
  os[1].r = 0;
  <D.4517>:
  i = 0;
  goto <D.4478>;
  <D.4477>:
  _2 = os[i].r;
  _3 = (int) _2;
  D.4518 = g (_3);
  s = D.4518 + s;
  i = i + 1;
  <D.4478>:
  if (i <= 1) goto <D.4477>; else goto <D.4475>;
  <D.4475>:
  D.4515 = s;
  goto <D.4520>;
  <D.4520>:
  os = {CLOBBER(eos)};
  goto <D.4519>;
  <D.4519>:
  return D.4515;
}



;; Function h (h, funcdef_no=1, decl_uid=4482, cgraph_uid=2, symbol_order=1)

void h (int * p, int c, int a)
{
  *p = a;
  if (c != 0) goto <D.4521>; else goto <D.4522>;
  <D.4521>:
  *p = 5;
  <D.4522>:
  return;
}



;; Function k (k, funcdef_no=2, decl_uid=4486, cgraph_uid=3, symbol_order=2)

void k (int * p, int c)
{
  if (c != 0) goto <D.4523>; else goto <D.4524>;
  <D.4523>:
  *p = 5;
  <D.4524>:
  return;
}



;; Function m (m, funcdef_no=3, decl_uid=4492, cgraph_uid=4, symbol_order=3)

void m (int * p, int c, int a, int b)
{
  if (c != 0) goto <D.4525>; else goto <D.4526>;
  <D.4525>:
  *p = a;
  goto <D.4527>;
  <D.4526>:
  *p = b;
  <D.4527>:
  return;
}



;; Function q (q, funcdef_no=4, decl_uid=4495, cgraph_uid=5, symbol_order=4)

int q (int c)
{
  int x;
  int D.4530;

  x = 1;
  take (&x);
  if (c != 0) goto <D.4528>; else goto <D.4529>;
  <D.4528>:
  x = 2;
  <D.4529>:
  D.4530 = x;
  goto <D.4532>;
  <D.4532>:
  x = {CLOBBER(eos)};
  goto <D.4531>;
  <D.4531>:
  return D.4530;
}



;; Function r (r, funcdef_no=5, decl_uid=4501, cgraph_uid=6, symbol_order=5)

int r (int c, int i, int j)
{
  int a[4];
  int D.4535;

  a[0] = 1;
  a[1] = 2;
  a[2] = 3;
  a[3] = 4;
  if (c != 0) goto <D.4533>; else goto <D.4534>;
  <D.4533>:
  a[i] = 0;
  <D.4534>:
  _1 = a[j];
  D.4535 = g (_1);
  goto <D.4537>;
  <D.4537>:
  a = {CLOBBER(eos)};
  goto <D.4536>;
  <D.4536>:
  return D.4535;
}



;; Function t (t, funcdef_no=6, decl_uid=4507, cgraph_uid=7, symbol_order=6)

void t (int * p, int c, int a)
{
  *p = a;
  g (1);
  if (c != 0) goto <D.4538>; else goto <D.4539>;
  <D.4538>:
  *p = 5;
  <D.4539>:
  return;
}


