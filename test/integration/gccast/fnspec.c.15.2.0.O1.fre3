
;; Function f1 (f1, funcdef_no=0, decl_uid=4484, cgraph_uid=1, symbol_order=0)

int f1 (const char * a, const char * b)
{
  int _1;
  _Bool _2;
  int _6;

  <bb 2> [local count: 1073741824]:
  _1 = strcmp (a_4(D), b_5(D));
  _2 = _1 == 0;
  _6 = (int) _2;
  return _6;

}



;; Function f2 (f2, funcdef_no=1, decl_uid=4488, cgraph_uid=2, symbol_order=1)

const void * f2 (const char * s, size_t n)
{
  const void * _4;

  <bb 2> [local count: 1073741824]:
  _4 = memchr (s_2(D), 120, n_3(D));
  return _4;

}



;; Function f3 (f3, funcdef_no=2, decl_uid=4492, cgraph_uid=3, symbol_order=2)

void f3 (char * p, size_t n)
{
  <bb 2> [local count: 1073741824]:
  memset (p_2(D), 0, n_3(D));
  return;

}



;; Function f4 (f4, funcdef_no=3, decl_uid=4495, cgraph_uid=4, symbol_order=3)

void f4 (char * p)
{
  char * _1;

  <bb 2> [local count: 1073741824]:
  _1 = p_2(D) + 4;
  memset (_1, 1, 40);
  return;

}



;; Function f5 (f5, funcdef_no=4, decl_uid=4500, cgraph_uid=5, symbol_order=4)

void f5 (char * d, const char * s, size_t n)
{
  <bb 2> [local count: 1073741824]:
  memcpy (d_2(D), s_3(D), n_4(D));
  return;

}



;; Function f6 (f6, funcdef_no=5, decl_uid=4503, cgraph_uid=6, symbol_order=5)

void * f6 (struct S * s)
{
  void * d;

  <bb 2> [local count: 1073741824]:
  if (s_3(D) != 0B)
    goto <bb 3>; [73.78%]
  else
    goto <bb 4>; [26.22%]

  <bb 3> [local count: 792206720]:
  d_5 = s_3(D)->data;
  free (s_3(D));

  <bb 4> [local count: 1073741824]:
  # d_1 = PHI <0B(2), d_5(3)>
  return d_1;

}



;; Function f7 (f7, funcdef_no=6, decl_uid=4508, cgraph_uid=7, symbol_order=6)

int f7 (const int * p, int i)
{
  long unsigned int _1;
  long unsigned int _2;
  const int * _3;

  <bb 2> [local count: 1073741824]:
  _1 = (long unsigned int) i_4(D);
  _2 = _1 * 4;
  _3 = p_5(D) + _2;
  __builtin_prefetch (_3);
  return i_4(D);

}



;; Function f8 (f8, funcdef_no=7, decl_uid=4513, cgraph_uid=8, symbol_order=7)

void * f8 (void * d, const void * s, size_t n)
{
  void * _6;

  <bb 2> [local count: 1073741824]:
  _6 = memcpy (d_2(D), s_3(D), n_4(D));
  return _6;

}


