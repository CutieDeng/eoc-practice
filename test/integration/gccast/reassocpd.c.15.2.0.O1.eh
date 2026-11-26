
;; Function noexit (noexit, funcdef_no=0, decl_uid=4470, cgraph_uid=1, symbol_order=0)

void noexit (struct set * p)
{
  int x;

  <D.4475>:
  x = get ();
  if (x < 0) goto <D.4484>; else goto <D.4485>;
  <D.4484>:
  stop ();
  <D.4485>:
  _1 = (long unsigned int) x;
  _2 = _1 >> 5;
  _3 = p->bits[_2];
  x.0_4 = (unsigned int) x;
  _5 = x.0_4 & 31;
  _6 = 1 << _5;
  _7 = (int) _6;
  _8 = (long unsigned int) x;
  _9 = _8 >> 5;
  _10 = _3 | _7;
  p->bits[_9] = _10;
  goto <D.4475>;
}



;; Function spin (spin, funcdef_no=1, decl_uid=4477, cgraph_uid=2, symbol_order=1)

void spin (struct set * p)
{
  int x;

  <D.4482>:
  x = get ();
  _1 = (long unsigned int) x;
  _2 = _1 >> 5;
  _3 = p->bits[_2];
  x.1_4 = (unsigned int) x;
  _5 = x.1_4 & 31;
  _6 = 1 << _5;
  _7 = (int) _6;
  _8 = _3 & _7;
  put (_8);
  goto <D.4482>;
}


