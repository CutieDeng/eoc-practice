
;; Function f (f, funcdef_no=0, decl_uid=4474, cgraph_uid=3, symbol_order=2)

int f (char * * argv, int j)
{
  int D.4496;

  _1 = (long unsigned int) j;
  _2 = _1 * 8;
  _3 = argv + _2;
  _4 = *_3;
  _5 = _4 + 1;
  _6 = *_5;
  _7 = (int) _6;
  switch (_7) <default: <D.4495>, case 98: <D.4476>, case 100: <D.4477>, case 120: <D.4478>>
  <D.4476>:
  a ();
  goto <D.4479>;
  <D.4477>:
  b ();
  goto <D.4479>;
  <D.4478>:
  a ();
  b ();
  goto <D.4479>;
  <D.4479>:
  <D.4495>:
  D.4496 = 0;
  goto <D.4497>;
  <D.4497>:
  return D.4496;
}



;; Function g (g, funcdef_no=1, decl_uid=4482, cgraph_uid=4, symbol_order=3)

long unsigned int g (char * * argv, int j)
{
  long unsigned int n;
  long unsigned int D.4500;

  _1 = (long unsigned int) j;
  _2 = _1 * 8;
  _3 = argv + _2;
  _4 = *_3;
  n = strlen (_4);
  if (n > 1) goto <D.4498>; else goto <D.4499>;
  <D.4498>:
  a ();
  <D.4499>:
  D.4500 = n;
  goto <D.4501>;
  <D.4501>:
  return D.4500;
}



;; Function h (h, funcdef_no=2, decl_uid=4486, cgraph_uid=5, symbol_order=4)

long unsigned int h (struct s * p)
{
  long unsigned int D.4502;

  _1 = p->name;
  _2 = strlen (_1);
  D.4502 = _2 + 1;
  goto <D.4503>;
  <D.4503>:
  return D.4502;
}



;; Function k (k, funcdef_no=3, decl_uid=4489, cgraph_uid=6, symbol_order=5)

long unsigned int k ()
{
  long unsigned int D.4504;

  gp.0_1 = gp;
  _2 = strlen (gp.0_1);
  D.4504 = _2 + 2;
  goto <D.4505>;
  <D.4505>:
  return D.4504;
}



;; Function m (m, funcdef_no=4, decl_uid=4492, cgraph_uid=7, symbol_order=6)

long unsigned int m (int i)
{
  long unsigned int D.4506;

  _1 = tab[i];
  _2 = strlen (_1);
  D.4506 = _2 + 3;
  goto <D.4507>;
  <D.4507>:
  return D.4506;
}


