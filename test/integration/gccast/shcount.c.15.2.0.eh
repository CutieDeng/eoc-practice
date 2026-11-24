
;; Function fdbit (fdbit, funcdef_no=0, decl_uid=4462, cgraph_uid=1, symbol_order=0)

long unsigned int fdbit (int fd)
{
  long unsigned int D.4486;

  fd.0_1 = (unsigned int) fd;
  _2 = fd.0_1 & 31;
  D.4486 = 1 << _2;
  goto <D.4487>;
  <D.4487>:
  return D.4486;
}



;; Function lsum (lsum, funcdef_no=1, decl_uid=4467, cgraph_uid=2, symbol_order=1)

int lsum (int v, long int a, long int b)
{
  int D.4488;

  _1 = (unsigned int) a;
  _2 = (unsigned int) b;
  _3 = _1 + _2;
  D.4488 = v << _3;
  goto <D.4489>;
  <D.4489>:
  return D.4488;
}



;; Function rneg (rneg, funcdef_no=2, decl_uid=4471, cgraph_uid=3, symbol_order=2)

unsigned int rneg (unsigned int v, long int n)
{
  unsigned int D.4490;

  _1 = (unsigned int) n;
  _2 = -_1;
  D.4490 = v >> _2;
  goto <D.4491>;
  <D.4491>:
  return D.4490;
}



;; Function cshift (cshift, funcdef_no=3, decl_uid=4475, cgraph_uid=4, symbol_order=3)

int cshift (int v, unsigned char c)
{
  int D.4492;

  _1 = (unsigned int) c;
  D.4492 = v << _1;
  goto <D.4493>;
  <D.4493>:
  return D.4492;
}



;; Function kshift (kshift, funcdef_no=4, decl_uid=4478, cgraph_uid=5, symbol_order=4)

long int kshift (long int v)
{
  long int D.4494;

  D.4494 = v >> 3;
  goto <D.4495>;
  <D.4495>:
  return D.4494;
}



;; Function mixed (mixed, funcdef_no=5, decl_uid=4483, cgraph_uid=6, symbol_order=5)

int mixed (int v, long unsigned int m, int k)
{
  int D.4496;

  _1 = (unsigned int) m;
  k.1_2 = (unsigned int) k;
  _3 = _1 ^ k.1_2;
  _4 = _3 & 7;
  D.4496 = v << _4;
  goto <D.4497>;
  <D.4497>:
  return D.4496;
}


