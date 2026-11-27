
;; Function swap (swap, funcdef_no=0, decl_uid=3608, cgraph_uid=1, symbol_order=0)

short unsigned int swap (short unsigned int x)
{
  union 
  {
    unsigned char b8[2];
    short unsigned int b16;
  } t;
  short unsigned int D.3629;

  _1 = x >> 8;
  _2 = (unsigned char) _1;
  t.b8[1] = _2;
  _3 = (unsigned char) x;
  t.b8[0] = _3;
  D.3629 = t.b16;
  goto <D.3631>;
  <D.3631>:
  t = {CLOBBER(eol)};
  goto <D.3630>;
  <D.3630>:
  return D.3629;
}



;; Function pairs (pairs, funcdef_no=1, decl_uid=3616, cgraph_uid=2, symbol_order=1)

int pairs (int a, int b)
{
  struct 
  {
    char c[3];
  } q;
  struct 
  {
    int lo;
    struct 
    {
      short int x;
      short int y;
    } in;
  } p;
  int D.3634;

  p.lo = a;
  _1 = (short int) b;
  p.in.x = _1;
  _2 = b >> 16;
  _3 = (short int) _2;
  p.in.y = _3;
  see (&p, 8);
  if (a > b) goto <D.3632>; else goto <D.3633>;
  <D.3632>:
  _4 = (char) a;
  q.c[0] = _4;
  see (&q, 3);
  q = {CLOBBER(eol)};
  <D.3633>:
  _5 = p.lo;
  _6 = p.in.y;
  _7 = (int) _6;
  D.3634 = _5 + _7;
  goto <D.3636>;
  <D.3636>:
  p = {CLOBBER(eol)};
  goto <D.3635>;
  <D.3635>:
  return D.3634;
}


