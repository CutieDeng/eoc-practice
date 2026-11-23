
;; Function f (f, funcdef_no=1, decl_uid=3620, cgraph_uid=2, symbol_order=1)

int f (int a, int * p)
{
  int D.3654;

  _1 = a * 3;
  D.3654 = pick (_1, p);
  goto <D.3655>;
  <D.3655>:
  return D.3654;
}



;; Function pick (pick, funcdef_no=0, decl_uid=3616, cgraph_uid=1, symbol_order=0)

int pick (int unused, int * p)
{
  int D.3656;

  _1 = *p;
  D.3656 = _1 + 1;
  goto <D.3657>;
  <D.3657>:
  return D.3656;
}



;; Function drive (drive, funcdef_no=3, decl_uid=3635, cgraph_uid=4, symbol_order=3)

void drive (void * ctx, int * p, int n)
{
  once (ctx, p, n);
  sink (p);
  return;
}



;; Function once (once, funcdef_no=2, decl_uid=3625, cgraph_uid=3, symbol_order=2)

void once (void * ctx, int * p, int n)
{
  int i;

  i = 0;
  goto <D.3631>;
  <D.3630>:
  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = p + _2;
  sink (_3);
  i = i + 1;
  <D.3631>:
  if (i < n) goto <D.3630>; else goto <D.3628>;
  <D.3628>:
  return;
}



;; Function g (g, funcdef_no=5, decl_uid=3643, cgraph_uid=6, symbol_order=5)

int g (struct pr s, int x)
{
  int D.3658;

  D.3658 = agg_unused (s, x);
  goto <D.3659>;
  <D.3659>:
  return D.3658;
}



;; Function agg_unused (agg_unused, funcdef_no=4, decl_uid=3639, cgraph_uid=5, symbol_order=4)

int agg_unused (struct pr s, int x)
{
  int D.3660;

  D.3660 = x * 2;
  goto <D.3661>;
  <D.3661>:
  return D.3660;
}



;; Function put (put, funcdef_no=7, decl_uid=3651, cgraph_uid=8, symbol_order=7)

void put (struct big * p, int a)
{
  *p = mk (a);
  return;
}



;; Function mk (mk, funcdef_no=6, decl_uid=3646, cgraph_uid=7, symbol_order=6)

struct big mk (int a)
{
  struct big b;

  fill (&b, a);
  <retval> = b;
  goto <D.3663>;
  <D.3663>:
  b = {CLOBBER(eol)};
  goto <D.3662>;
  <D.3662>:
  return <retval>;
}


