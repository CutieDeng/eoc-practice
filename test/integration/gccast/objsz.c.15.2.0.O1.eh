
;; Function f_phi (f_phi, funcdef_no=3, decl_uid=5692, cgraph_uid=4, symbol_order=3)

void f_phi (int c)
{
  char * q;
  char * p;

  if (c != 0) goto <D.5725>; else goto <D.5726>;
  <D.5725>:
  p = &gbuf + 8;
  goto <D.5727>;
  <D.5726>:
  p = &gbuf + 16;
  <D.5727>:
  _1 = __builtin_object_size (p, 0);
  use (_1);
  _2 = __builtin_object_size (p, 2);
  use (_2);
  q = p + 18446744073709551612;
  _3 = __builtin_object_size (q, 0);
  use (_3);
  _4 = __builtin_object_size (q, 2);
  use (_4);
  return;
}



;; Function f_alloc (f_alloc, funcdef_no=4, decl_uid=5698, cgraph_uid=5, symbol_order=4)

void f_alloc (const char * s, long unsigned int n)
{
  char * d;
  char * v;
  char * z;
  char * r;
  char * m;

  m = malloc (24);
  _1 = __builtin_object_size (m, 0);
  r = __builtin___memcpy_chk (m, s, 20, _1);
  _2 = r + 3;
  _3 = __builtin_object_size (_2, 0);
  use (_3);
  sink (r);
  z = calloc (3, 5);
  _4 = __builtin_object_size (z, 1);
  use (_4);
  v = malloc (n);
  _5 = __builtin_object_size (v, 0);
  use (_5);
  d = strdup ("hello");
  _6 = __builtin_object_size (d, 0);
  use (_6);
  sink (z);
  sink (v);
  sink (d);
  return;
}



;; Function f_loop (f_loop, funcdef_no=5, decl_uid=5706, cgraph_uid=6, symbol_order=5)

long unsigned int f_loop (int n)
{
  int i;
  long unsigned int s;
  char * p;
  long unsigned int D.5728;

  p = &gbuf;
  s = 0;
  i = 0;
  goto <D.5714>;
  <D.5713>:
  p = p + 2;
  _1 = __builtin_object_size (p, 2);
  s = s + _1;
  i = i + 1;
  <D.5714>:
  if (i < n) goto <D.5713>; else goto <D.5711>;
  <D.5711>:
  D.5728 = s;
  goto <D.5729>;
  <D.5729>:
  return D.5728;
}



;; Function f_flex (f_flex, funcdef_no=6, decl_uid=5717, cgraph_uid=7, symbol_order=6)

void f_flex (struct T * t, struct S * s)
{
  _1 = &t->u;
  _2 = __builtin_object_size (_1, 1);
  use (_2);
  _3 = &s->buf;
  _4 = __builtin_object_size (_3, 1);
  use (_4);
  _5 = &s->tail;
  _6 = __builtin_object_size (_5, 1);
  use (_6);
  _7 = &s->buf[2];
  _8 = __builtin_object_size (_7, 3);
  use (_8);
  return;
}



;; Function f_chk (f_chk, funcdef_no=7, decl_uid=5722, cgraph_uid=8, symbol_order=7)

void f_chk (char * dst, const char * src, long unsigned int n)
{
  _1 = __builtin_object_size (dst, 0);
  __builtin___memcpy_chk (dst, src, n, _1);
  _2 = &gbuf + 4;
  _3 = &gbuf + 4;
  _4 = __builtin_object_size (_3, 0);
  __builtin___memcpy_chk (_2, src, n, _4);
  return;
}


