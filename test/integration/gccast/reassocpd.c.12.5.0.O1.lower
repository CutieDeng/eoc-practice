
;; Function noexit (noexit, funcdef_no=0, decl_uid=3613, cgraph_uid=1, symbol_order=0)

void noexit (struct set * p)
{
  int x;

  <D.3618>:
  x = get ();
  if (x < 0) goto <D.3627>; else goto <D.3628>;
  <D.3627>:
  stop ();
  <D.3628>:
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
  goto <D.3618>;
}



;; Function spin (spin, funcdef_no=1, decl_uid=3620, cgraph_uid=2, symbol_order=1)

void spin (struct set * p)
{
  int x;

  <D.3625>:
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
  goto <D.3625>;
}


