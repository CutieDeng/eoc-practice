
;; Function swap (swap, funcdef_no=0, decl_uid=4465, cgraph_uid=1, symbol_order=0)

short unsigned int swap (short unsigned int x)
{
  union 
  {
    unsigned char b8[2];
    short unsigned int b16;
  } t;
  short unsigned int D.4486;

  _1 = x >> 8;
  _2 = (unsigned char) _1;
  t.b8[1] = _2;
  _3 = (unsigned char) x;
  t.b8[0] = _3;
  D.4486 = t.b16;
  goto <D.4488>;
  <D.4488>:
  t = {CLOBBER(eos)};
  goto <D.4487>;
  <D.4487>:
  return D.4486;
}



;; Function pairs (pairs, funcdef_no=1, decl_uid=4473, cgraph_uid=2, symbol_order=1)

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
  int D.4491;

  p.lo = a;
  _1 = (short int) b;
  p.in.x = _1;
  _2 = b >> 16;
  _3 = (short int) _2;
  p.in.y = _3;
  see (&p, 8);
  if (a > b) goto <D.4489>; else goto <D.4490>;
  <D.4489>:
  _4 = (char) a;
  q.c[0] = _4;
  see (&q, 3);
  q = {CLOBBER(eos)};
  <D.4490>:
  _5 = p.lo;
  _6 = p.in.y;
  _7 = (int) _6;
  D.4491 = _5 + _7;
  goto <D.4493>;
  <D.4493>:
  p = {CLOBBER(eos)};
  goto <D.4492>;
  <D.4492>:
  return D.4491;
}


