
;; Function f_arr (f_arr, funcdef_no=3, decl_uid=5711, cgraph_uid=7, symbol_order=6)

void f_arr (int * p)
{
  int l[4];

  arr4 (&l, &g4);
  _1 = &g8 + 4;
  arr4 (_1, p);
  arr4 (p, p);
  sink (&l);
  l = {CLOBBER(eos)};
  return;
}



;; Function f_static (f_static, funcdef_no=4, decl_uid=5715, cgraph_uid=8, symbol_order=7)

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



;; Function f_attr (f_attr, funcdef_no=5, decl_uid=5720, cgraph_uid=9, symbol_order=8)

void f_attr (int c, const char * s)
{
  char * p;

  if (c != 0) goto <D.5740>; else goto <D.5741>;
  <D.5740>:
  p = &gbuf + 4;
  goto <D.5742>;
  <D.5741>:
  p = &gbuf + 12;
  <D.5742>:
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



;; Function f_ind (f_ind, funcdef_no=6, decl_uid=5725, cgraph_uid=10, symbol_order=9)

void f_ind (void (*arrfn) (int *, int *) fp, int * q)
{
  fp (&g4, q);
  _1 = q + 8;
  fp (q, _1);
  return;
}



;; Function f_ind2 (f_ind2, funcdef_no=7, decl_uid=5730, cgraph_uid=11, symbol_order=10)

void f_ind2 (void (*<T893>) (const void *, long unsigned int) fp, const char * s, int c)
{
  const char * p;

  if (c != 0) goto <D.5743>; else goto <D.5744>;
  <D.5743>:
  p = s;
  goto <D.5745>;
  <D.5744>:
  p = &gbuf + 2;
  <D.5745>:
  fp (p, 4);
  _1 = &gbuf + 2;
  fp (_1, 8);
  fp (s, 1);
  return;
}



;; Function f_str (f_str, funcdef_no=8, decl_uid=5736, cgraph_uid=12, symbol_order=11)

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


