
;; Function f (f, funcdef_no=1, decl_uid=4477, cgraph_uid=2, symbol_order=1)

int f (int a, int * p)
{
  int _6;
  int _7;

  <bb 2> [local count: 1073741824]:
  _6 = *p_4(D);
  _7 = _6 + 1;
  return _7;

}



;; Function drive (drive, funcdef_no=3, decl_uid=4492, cgraph_uid=4, symbol_order=3)

void drive (void * ctx, int * p, int n)
{
  int i;
  long unsigned int _8;
  long unsigned int _9;
  int * _10;

  <bb 2> [local count: 1073741824]:
  if (n_4(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 3> [local count: 8687547538]:
  # i_15 = PHI <i_11(3), 0(2)>
  _8 = (long unsigned int) i_15;
  _9 = _8 * 4;
  _10 = p_3(D) + _9;
  sink (_10);
  i_11 = i_15 + 1;
  if (n_4(D) > i_11)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 4> [local count: 1073741824]:
  sink (p_3(D));
  return;

}



;; Function g (g, funcdef_no=5, decl_uid=4500, cgraph_uid=6, symbol_order=5)

int g (struct pr s, int x)
{
  int _4;

  <bb 2> [local count: 1073741824]:
  _4 = x_2(D) * 2;
  return _4;

}



;; Function put (put, funcdef_no=7, decl_uid=4508, cgraph_uid=8, symbol_order=7)

void put (struct big * p, int a)
{
  struct big b;
  struct big D.4558;

  <bb 2> [local count: 1073741824]:
  fill (&b, a_3(D));
  D.4558 = b;
  b ={v} {CLOBBER(eos)};
  *p_2(D) = D.4558;
  D.4558 ={v} {CLOBBER(eos)};
  return;

}


