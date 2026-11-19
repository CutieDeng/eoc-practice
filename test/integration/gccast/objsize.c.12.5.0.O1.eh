
;; Function f_arr (f_arr, funcdef_no=1, decl_uid=4262, cgraph_uid=2, symbol_order=2)

void f_arr (int i)
{
  struct S s;
  char arr[4];

  use (4);
  use (3);
  use (0);
  use (8);
  use (18);
  use (4);
  use (24);
  use (8);
  __builtin_snprintf (&arr, 4, "%d", i);
  __builtin_snprintf (&s.buf, 8, "%d", i);
  arr = {CLOBBER(eol)};
  s = {CLOBBER(eol)};
  return;
}



;; Function f_glob (f_glob, funcdef_no=2, decl_uid=4267, cgraph_uid=3, symbol_order=3)

void f_glob ()
{
  _1 = &glob + 3;
  _2 = __builtin_object_size (_1, 0);
  use (_2);
  use (18446744073709551615);
  use (0);
  use (7);
  use (16);
  return;
}



;; Function f_reg (f_reg, funcdef_no=3, decl_uid=4270, cgraph_uid=4, symbol_order=4)

int f_reg (int v)
{
  int x;
  int D.4284;

  x = v;
  use (4);
  x.0_1 = x;
  D.4284 = x.0_1 + 1;
  goto <D.4286>;
  <D.4286>:
  x = {CLOBBER(eol)};
  goto <D.4285>;
  <D.4285>:
  return D.4284;
}



;; Function f_len (f_len, funcdef_no=4, decl_uid=4275, cgraph_uid=5, symbol_order=5)

long unsigned int f_len (const char * s, int k)
{
  long unsigned int n;
  long unsigned int D.4288;
  long unsigned int D.4287;

  n = strlen (s);
  _1 = name (k);
  D.4287 = strlen (_1);
  n = D.4287 + n;
  D.4288 = n;
  goto <D.4289>;
  <D.4289>:
  return D.4288;
}



;; Function f_lenr (f_lenr, funcdef_no=5, decl_uid=4280, cgraph_uid=6, symbol_order=6)

int f_lenr (const char * s, int k)
{
  int r;
  int D.4291;
  long unsigned int D.4290;

  r = k;
  _1 = strlen (s);
  _2 = (unsigned int) _1;
  r.1_3 = (unsigned int) r;
  _4 = _2 + r.1_3;
  r = (int) _4;
  _5 = name (r);
  D.4290 = strlen (_5);
  _6 = (unsigned int) D.4290;
  r.2_7 = (unsigned int) r;
  _8 = _6 + r.2_7;
  r = (int) _8;
  D.4291 = r;
  goto <D.4292>;
  <D.4292>:
  return D.4291;
}


