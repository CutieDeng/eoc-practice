
;; Function f1 (f1, funcdef_no=0, decl_uid=4484, cgraph_uid=1, symbol_order=0)

int f1 (const char * a, const char * b)
{
  int D.4516;

  _1 = strcmp (a, b);
  _2 = _1 == 0;
  D.4516 = (int) _2;
  goto <D.4517>;
  <D.4517>:
  return D.4516;
}



;; Function f2 (f2, funcdef_no=1, decl_uid=4488, cgraph_uid=2, symbol_order=1)

const void * f2 (const char * s, size_t n)
{
  const void * D.4518;

  D.4518 = memchr (s, 120, n);
  goto <D.4519>;
  <D.4519>:
  return D.4518;
}



;; Function f3 (f3, funcdef_no=2, decl_uid=4492, cgraph_uid=3, symbol_order=2)

void f3 (char * p, size_t n)
{
  memset (p, 0, n);
  return;
}



;; Function f4 (f4, funcdef_no=3, decl_uid=4495, cgraph_uid=4, symbol_order=3)

void f4 (char * p)
{
  _1 = p + 4;
  memset (_1, 1, 40);
  return;
}



;; Function f5 (f5, funcdef_no=4, decl_uid=4500, cgraph_uid=5, symbol_order=4)

void f5 (char * d, const char * s, size_t n)
{
  memcpy (d, s, n);
  return;
}



;; Function f6 (f6, funcdef_no=5, decl_uid=4503, cgraph_uid=6, symbol_order=5)

void * f6 (struct S * s)
{
  void * d;
  void * D.4522;

  d = 0B;
  if (s != 0B) goto <D.4520>; else goto <D.4521>;
  <D.4520>:
  d = s->data;
  free (s);
  <D.4521>:
  D.4522 = d;
  goto <D.4523>;
  <D.4523>:
  return D.4522;
}



;; Function f7 (f7, funcdef_no=6, decl_uid=4508, cgraph_uid=7, symbol_order=6)

int f7 (const int * p, int i)
{
  int D.4524;

  _1 = (long unsigned int) i;
  _2 = _1 * 4;
  _3 = p + _2;
  __builtin_prefetch (_3);
  D.4524 = i;
  goto <D.4525>;
  <D.4525>:
  return D.4524;
}



;; Function f8 (f8, funcdef_no=7, decl_uid=4513, cgraph_uid=8, symbol_order=7)

void * f8 (void * d, const void * s, size_t n)
{
  void * D.4526;

  D.4526 = memcpy (d, s, n);
  goto <D.4527>;
  <D.4527>:
  return D.4526;
}


