
;; Function q1 (q1, funcdef_no=0, decl_uid=4478, cgraph_uid=1, symbol_order=0)

void q1 (char * d, const char * s)
{
  strcpy (d, s);
  strcpy (d, s);
  return;
}



;; Function q2 (q2, funcdef_no=1, decl_uid=4484, cgraph_uid=2, symbol_order=1)

void q2 (char * a, char * b, int c, const char * s)
{
  char * p;

  if (c != 0) goto <D.4512>; else goto <D.4513>;
  <D.4512>:
  p = a;
  goto <D.4514>;
  <D.4513>:
  p = b;
  <D.4514>:
  strcpy (p, s);
  return;
}



;; Function q3 (q3, funcdef_no=2, decl_uid=4488, cgraph_uid=3, symbol_order=2)

int q3 (const char * s)
{
  struct T t;
  int D.4515;

  t.n = 1;
  strcpy (&t.name, s);
  use (&t.name);
  D.4515 = t.n;
  goto <D.4517>;
  <D.4517>:
  t = {CLOBBER(eos)};
  goto <D.4516>;
  <D.4516>:
  return D.4515;
}



;; Function q4 (q4, funcdef_no=3, decl_uid=4492, cgraph_uid=4, symbol_order=3)

void q4 (const char * s)
{
  char * p;

  p = malloc (16);
  if (p != 0B) goto <D.4518>; else goto <D.4519>;
  <D.4518>:
  strcpy (p, s);
  use (p);
  <D.4519>:
  return;
}



;; Function q5 (q5, funcdef_no=4, decl_uid=4496, cgraph_uid=5, symbol_order=4)

void q5 (const char * s)
{
  char buf[32];

  strcpy (&buf, s);
  use (&buf);
  buf = {CLOBBER(eos)};
  return;
}



;; Function q6 (q6, funcdef_no=5, decl_uid=4502, cgraph_uid=6, symbol_order=5)

void q6 (char * d, const char * s, size_t n)
{
  _1 = d + 2;
  memcpy (_1, s, n);
  _2 = s + 1;
  memcpy (d, _2, n);
  return;
}



;; Function q7 (q7, funcdef_no=6, decl_uid=4508, cgraph_uid=7, symbol_order=6)

void q7 (char * * pp, char * b, int c, const char * s)
{
  char * p;

  if (c != 0) goto <D.4520>; else goto <D.4521>;
  <D.4520>:
  p = *pp;
  goto <D.4522>;
  <D.4521>:
  p = b;
  <D.4522>:
  strcpy (p, s);
  return;
}


