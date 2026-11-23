
;; Function f (f, funcdef_no=1, decl_uid=4477, cgraph_uid=2, symbol_order=1)

int f (int a, int * p)
{
  int D.4511;

  _1 = a * 3;
  D.4511 = pick (_1, p);
  goto <D.4512>;
  <D.4512>:
  return D.4511;
}



;; Function pick (pick, funcdef_no=0, decl_uid=4473, cgraph_uid=1, symbol_order=0)

int pick (int unused, int * p)
{
  int D.4513;

  _1 = *p;
  D.4513 = _1 + 1;
  goto <D.4514>;
  <D.4514>:
  return D.4513;
}



;; Function drive (drive, funcdef_no=3, decl_uid=4492, cgraph_uid=4, symbol_order=3)

void drive (void * ctx, int * p, int n)
{
  once (ctx, p, n);
  sink (p);
  return;
}



;; Function once (once, funcdef_no=2, decl_uid=4482, cgraph_uid=3, symbol_order=2)

void once (void * ctx, int * p, int n)
{
  int i;

  i = 0;
  goto <D.4488>;
  <D.4487>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = p + _2;
  sink (_3);
  i = i + 1;
  <D.4488>:
  if (i < n) goto <D.4487>; else goto <D.4485>;
  <D.4485>:
  return;
}



;; Function g (g, funcdef_no=5, decl_uid=4500, cgraph_uid=6, symbol_order=5)

int g (struct pr s, int x)
{
  int D.4515;

  D.4515 = agg_unused (s, x);
  goto <D.4516>;
  <D.4516>:
  return D.4515;
}



;; Function agg_unused (agg_unused, funcdef_no=4, decl_uid=4496, cgraph_uid=5, symbol_order=4)

int agg_unused (struct pr s, int x)
{
  int D.4517;

  D.4517 = x * 2;
  goto <D.4518>;
  <D.4518>:
  return D.4517;
}



;; Function put (put, funcdef_no=7, decl_uid=4508, cgraph_uid=8, symbol_order=7)

void put (struct big * p, int a)
{
  *p = mk (a);
  return;
}



;; Function mk (mk, funcdef_no=6, decl_uid=4503, cgraph_uid=7, symbol_order=6)

struct big mk (int a)
{
  struct big b;

  fill (&b, a);
  <retval> = b;
  goto <D.4520>;
  <D.4520>:
  b = {CLOBBER(eos)};
  goto <D.4519>;
  <D.4519>:
  return <retval>;
}


