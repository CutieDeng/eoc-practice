
;; Function swap (swap, funcdef_no=0, decl_uid=3608, cgraph_uid=1, symbol_order=0)

short unsigned int swap (short unsigned int x)
{
  union 
  {
    unsigned char b8[2];
    short unsigned int b16;
  } t;
  short unsigned int _1;
  unsigned char _2;
  unsigned char _3;
  short unsigned int _8;

  <bb 2> [local count: 1073741824]:
  _1 = x_4(D) >> 8;
  _2 = (unsigned char) _1;
  t.b8[1] = _2;
  _3 = (unsigned char) x_4(D);
  t.b8[0] = _3;
  _8 = t.b16;
  t ={v} {CLOBBER(eol)};
  return _8;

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
  short int _1;
  int _2;
  short int _3;
  char _4;
  int _5;
  short int _6;
  int _7;
  int _19;

  <bb 2> [local count: 1073741824]:
  p.lo = a_10(D);
  _1 = (short int) b_12(D);
  p.in.x = _1;
  _2 = b_12(D) >> 16;
  _3 = (short int) _2;
  p.in.y = _3;
  see (&p, 8);
  if (a_10(D) > b_12(D))
    goto <bb 3>; [33.00%]
  else
    goto <bb 4>; [67.00%]

  <bb 3> [local count: 354334800]:
  _4 = (char) a_10(D);
  q.c[0] = _4;
  see (&q, 3);
  q ={v} {CLOBBER(eol)};

  <bb 4> [local count: 1073741824]:
  _5 = p.lo;
  _6 = p.in.y;
  _7 = (int) _6;
  _19 = _5 + _7;
  p ={v} {CLOBBER(eol)};
  return _19;

}


