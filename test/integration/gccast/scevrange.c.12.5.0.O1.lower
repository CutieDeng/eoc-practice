
;; Function up (up, funcdef_no=1, decl_uid=4055, cgraph_uid=2, symbol_order=1)

void up (int n)
{
  int i;

  i = 0;
  goto <D.4061>;
  <D.4060>:
  printf ("plane %d\n", i);
  i = i + 1;
  <D.4061>:
  if (i < n) goto <D.4060>; else goto <D.4058>;
  <D.4058>:
  return;
}



;; Function down (down, funcdef_no=2, decl_uid=4063, cgraph_uid=3, symbol_order=2)

void down (int n)
{
  int i;

  i = n;
  goto <D.4069>;
  <D.4068>:
  printf ("%d,", i);
  i = i + -1;
  <D.4069>:
  if (i > 0) goto <D.4068>; else goto <D.4066>;
  <D.4066>:
  return;
}



;; Function counted (counted, funcdef_no=3, decl_uid=4071, cgraph_uid=4, symbol_order=3)

void counted ()
{
  int i;

  i = 0;
  goto <D.4077>;
  <D.4076>:
  printf ("%d;", i);
  i = i + 1;
  <D.4077>:
  if (i <= 99) goto <D.4076>; else goto <D.4074>;
  <D.4074>:
  return;
}



;; Function conv (conv, funcdef_no=4, decl_uid=4080, cgraph_uid=5, symbol_order=4)

void conv (long int * a, int n)
{
  int i;

  i = 0;
  goto <D.4086>;
  <D.4085>:
  _1 = (long unsigned int) i;
  _2 = _1 * 8;
  _3 = a + _2;
  _4 = get (i);
  *_3 = _4;
  _5 = (long unsigned int) i;
  _6 = _5 * 8;
  _7 = a + _6;
  _8 = *_7;
  printf ("%d:%ld\n", i, _8);
  i = i + 1;
  <D.4086>:
  if (i < n) goto <D.4085>; else goto <D.4083>;
  <D.4083>:
  return;
}


