
;; Function q1 (q1, funcdef_no=0, decl_uid=3621, cgraph_uid=1, symbol_order=0)

void q1 (char * d, const char * s)
{
  strcpy (d, s);
  strcpy (d, s);
  return;
}



;; Function q2 (q2, funcdef_no=1, decl_uid=3627, cgraph_uid=2, symbol_order=1)

void q2 (char * a, char * b, int c, const char * s)
{
  char * p;
  char * iftmp.0;

  if (c != 0) goto <D.3656>; else goto <D.3657>;
  <D.3656>:
  iftmp.0 = a;
  goto <D.3658>;
  <D.3657>:
  iftmp.0 = b;
  <D.3658>:
  p = iftmp.0;
  strcpy (p, s);
  return;
}



;; Function q3 (q3, funcdef_no=2, decl_uid=3631, cgraph_uid=3, symbol_order=2)

int q3 (const char * s)
{
  struct T t;
  int D.3659;

  t.n = 1;
  strcpy (&t.name, s);
  use (&t.name);
  D.3659 = t.n;
  goto <D.3661>;
  <D.3661>:
  t = {CLOBBER(eol)};
  goto <D.3660>;
  <D.3660>:
  return D.3659;
}



;; Function q4 (q4, funcdef_no=3, decl_uid=3635, cgraph_uid=4, symbol_order=3)

void q4 (const char * s)
{
  char * p;

  p = malloc (16);
  if (p != 0B) goto <D.3662>; else goto <D.3663>;
  <D.3662>:
  strcpy (p, s);
  use (p);
  <D.3663>:
  return;
}



;; Function q5 (q5, funcdef_no=4, decl_uid=3639, cgraph_uid=5, symbol_order=4)

void q5 (const char * s)
{
  char buf[32];

  strcpy (&buf, s);
  use (&buf);
  buf = {CLOBBER(eol)};
  return;
}



;; Function q6 (q6, funcdef_no=5, decl_uid=3645, cgraph_uid=6, symbol_order=5)

void q6 (char * d, const char * s, size_t n)
{
  _1 = d + 2;
  memcpy (_1, s, n);
  _2 = s + 1;
  memcpy (d, _2, n);
  return;
}



;; Function q7 (q7, funcdef_no=6, decl_uid=3651, cgraph_uid=7, symbol_order=6)

void q7 (char * * pp, char * b, int c, const char * s)
{
  char * p;
  char * iftmp.1;

  if (c != 0) goto <D.3665>; else goto <D.3666>;
  <D.3665>:
  iftmp.1 = *pp;
  goto <D.3667>;
  <D.3666>:
  iftmp.1 = b;
  <D.3667>:
  p = iftmp.1;
  strcpy (p, s);
  return;
}


