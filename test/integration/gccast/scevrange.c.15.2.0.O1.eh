
;; Function up (up, funcdef_no=1, decl_uid=4912, cgraph_uid=2, symbol_order=1)

void up (int n)
{
  int i;

  i = 0;
  goto <D.4918>;
  <D.4917>:
  printf ("plane %d\n", i);
  i = i + 1;
  <D.4918>:
  if (i < n) goto <D.4917>; else goto <D.4915>;
  <D.4915>:
  return;
}



;; Function down (down, funcdef_no=2, decl_uid=4920, cgraph_uid=3, symbol_order=2)

void down (int n)
{
  int i;

  i = n;
  goto <D.4926>;
  <D.4925>:
  printf ("%d,", i);
  i = i + -1;
  <D.4926>:
  if (i > 0) goto <D.4925>; else goto <D.4923>;
  <D.4923>:
  return;
}



;; Function counted (counted, funcdef_no=3, decl_uid=4928, cgraph_uid=4, symbol_order=3)

void counted ()
{
  int i;

  i = 0;
  goto <D.4934>;
  <D.4933>:
  printf ("%d;", i);
  i = i + 1;
  <D.4934>:
  if (i <= 99) goto <D.4933>; else goto <D.4931>;
  <D.4931>:
  return;
}



;; Function conv (conv, funcdef_no=4, decl_uid=4937, cgraph_uid=5, symbol_order=4)

void conv (long int * a, int n)
{
  int i;

  i = 0;
  goto <D.4943>;
  <D.4942>:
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
  <D.4943>:
  if (i < n) goto <D.4942>; else goto <D.4940>;
  <D.4940>:
  return;
}


