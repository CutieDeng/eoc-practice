
;; Function f_arr (f_arr, funcdef_no=3, decl_uid=4854, cgraph_uid=4, symbol_order=6)

void f_arr (int * p)
{
  int l[4];

  arr4 (&l, &g4);
  _1 = &g8 + 4;
  arr4 (_1, p);
  arr4 (p, p);
  sink (&l);
  l = {CLOBBER(eol)};
  return;
}



;; Function f_static (f_static, funcdef_no=4, decl_uid=4858, cgraph_uid=5, symbol_order=7)

void f_static (int n)
{
  int * m;

  _1 = (long unsigned int) n;
  _2 = _1 * 4;
  m = malloc (_2);
  arrs (n, m);
  arrs (n, &g8);
  vla (n, m);
  _3 = &g8 + 8;
  vla (3, _3);
  unb (m);
  free (m);
  return;
}



;; Function f_attr (f_attr, funcdef_no=5, decl_uid=4863, cgraph_uid=6, symbol_order=8)

void f_attr (int c, const char * s)
{
  char * p;
  char * iftmp.0;

  if (c != 0) goto <D.4884>; else goto <D.4885>;
  <D.4884>:
  iftmp.0 = &gbuf + 4;
  goto <D.4886>;
  <D.4885>:
  iftmp.0 = &gbuf + 12;
  <D.4886>:
  p = iftmp.0;
  rd (p, 8);
  wr (1, p);
  rw (p, 4, s);
  _1 = p + 1;
  rw (&gbuf, c, _1);
  none (p);
  none (0B);
  rd (0B, 0);
  return;
}



;; Function f_ind (f_ind, funcdef_no=6, decl_uid=4868, cgraph_uid=7, symbol_order=9)

void f_ind (void (*arrfn) (int *, int *) fp, int * q)
{
  fp (&g4, q);
  _1 = q + 8;
  fp (q, _1);
  return;
}



;; Function f_ind2 (f_ind2, funcdef_no=7, decl_uid=4873, cgraph_uid=8, symbol_order=10)

void f_ind2 (void (*<T7c8>) (const void *, long unsigned int) fp, const char * s, int c)
{
  const char * p;
  const char * iftmp.1;

  if (c != 0) goto <D.4888>; else goto <D.4889>;
  <D.4888>:
  iftmp.1 = s;
  goto <D.4890>;
  <D.4889>:
  iftmp.1 = &gbuf + 2;
  <D.4890>:
  p = iftmp.1;
  fp (p, 4);
  _1 = &gbuf + 2;
  fp (_1, 8);
  fp (s, 1);
  return;
}



;; Function f_str (f_str, funcdef_no=8, decl_uid=4879, cgraph_uid=9, symbol_order=11)

void f_str (char * d, const char * s, long unsigned int n)
{
  char * t;

  t = malloc (n);
  _1 = strlen (s);
  rd (s, _1);
  rd (t, n);
  _2 = __builtin_object_size (d, 0);
  __builtin___memcpy_chk (d, t, n, _2);
  _3 = (int) n;
  rw (d, _3, t);
  free (t);
  return;
}


