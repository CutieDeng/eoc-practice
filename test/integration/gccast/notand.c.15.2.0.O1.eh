
;; Function main (main, funcdef_no=0, decl_uid=4467, cgraph_uid=1, symbol_order=0)

int main (int argc, char * * argv)
{
  char * old;
  _Bool dbg;
  int D.4497;

  dbg = 0;
  old = 0B;
  if (argc > 1) goto <D.4493>; else goto <D.4494>;
  <D.4493>:
  dbg = 1;
  <D.4494>:
  _1 = get ();
  if (_1 != 0) goto <D.4495>; else goto <D.4496>;
  <D.4495>:
  D.4497 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4500>;
  <D.4496>:
  _2 = old == 0B;
  _3 = ~dbg;
  _4 = _2 & _3;
  if (_4 != 0) goto <D.4498>; else goto <D.4499>;
  <D.4498>:
  set (1);
  <D.4499>:
  D.4497 = 0;
  goto <D.4500>;
  D.4497 = 0;
  goto <D.4500>;
  <D.4500>:
  return D.4497;
}



;; Function f (f, funcdef_no=1, decl_uid=4472, cgraph_uid=2, symbol_order=1)

int f (int x)
{
  int D.4501;

  _1 = ~x;
  D.4501 = _1 & 1;
  goto <D.4502>;
  <D.4502>:
  return D.4501;
}



;; Function g (g, funcdef_no=2, decl_uid=4475, cgraph_uid=3, symbol_order=2)

int g (int y)
{
  int x;
  int D.4503;

  x = y & 3;
  set (x);
  _1 = ~x;
  D.4503 = _1 & 3;
  goto <D.4504>;
  <D.4504>:
  return D.4503;
}



;; Function h (h, funcdef_no=3, decl_uid=4479, cgraph_uid=4, symbol_order=3)

int h (int x)
{
  int m;
  int D.4505;

  m = -1;
  D.4505 = x ^ m;
  goto <D.4506>;
  <D.4506>:
  return D.4505;
}



;; Function k (k, funcdef_no=4, decl_uid=4484, cgraph_uid=5, symbol_order=4)

int k (int a, int b)
{
  _Bool one;
  _Bool c;
  int D.4507;

  c = a < b;
  one = 1;
  _1 = c ^ one;
  D.4507 = (int) _1;
  goto <D.4508>;
  <D.4508>:
  return D.4507;
}



;; Function e (e, funcdef_no=5, decl_uid=4489, cgraph_uid=6, symbol_order=5)

int e ()
{
  short unsigned int t;
  int D.4511;

  t = 48640;
  t.0_1 = &t;
  _2 = MEM[(unsigned char *)t.0_1];
  if (_2 == 190) goto <D.4509>; else goto <D.4510>;
  <D.4509>:
  D.4511 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4515>;
  <D.4510>:
  _3 = &t + 1;
  _4 = *_3;
  if (_4 == 190) goto <D.4512>; else goto <D.4513>;
  <D.4512>:
  D.4511 = 2;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4515>;
  <D.4513>:
  D.4511 = 0;
  goto <D.4515>;
  <D.4515>:
  t = {CLOBBER(eos)};
  goto <D.4514>;
  <D.4514>:
  return D.4511;
}


