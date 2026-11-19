
;; Function f_arr (f_arr, funcdef_no=1, decl_uid=5119, cgraph_uid=3, symbol_order=2)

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
  arr = {CLOBBER(eos)};
  s = {CLOBBER(eos)};
  return;
}



;; Function f_glob (f_glob, funcdef_no=2, decl_uid=5124, cgraph_uid=4, symbol_order=3)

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



;; Function f_reg (f_reg, funcdef_no=3, decl_uid=5127, cgraph_uid=5, symbol_order=4)

int f_reg (int v)
{
  int x;
  int D.5141;

  x = v;
  use (4);
  x.0_1 = x;
  D.5141 = x.0_1 + 1;
  goto <D.5143>;
  <D.5143>:
  x = {CLOBBER(eos)};
  goto <D.5142>;
  <D.5142>:
  return D.5141;
}



;; Function f_len (f_len, funcdef_no=4, decl_uid=5132, cgraph_uid=6, symbol_order=5)

long unsigned int f_len (const char * s, int k)
{
  long unsigned int n;
  long unsigned int D.5145;
  long unsigned int D.5144;

  n = strlen (s);
  _1 = name (k);
  D.5144 = strlen (_1);
  n = D.5144 + n;
  D.5145 = n;
  goto <D.5146>;
  <D.5146>:
  return D.5145;
}



;; Function f_lenr (f_lenr, funcdef_no=5, decl_uid=5137, cgraph_uid=7, symbol_order=6)

int f_lenr (const char * s, int k)
{
  int r;
  int D.5148;
  long unsigned int D.5147;

  r = k;
  _1 = strlen (s);
  _2 = (unsigned int) _1;
  r.1_3 = (unsigned int) r;
  _4 = _2 + r.1_3;
  r = (int) _4;
  _5 = name (r);
  D.5147 = strlen (_5);
  _6 = (unsigned int) D.5147;
  r.2_7 = (unsigned int) r;
  _8 = _6 + r.2_7;
  r = (int) _8;
  D.5148 = r;
  goto <D.5149>;
  <D.5149>:
  return D.5148;
}


