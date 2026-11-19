
;; Function f_arr (f_arr, funcdef_no=0, decl_uid=3608, cgraph_uid=1, symbol_order=0)

__attribute__((access ("^1[ ]", )))
int f_arr (int argc, char * * argv)
{
  int D.3630;

  use (argc);
  _1 = *argv;
  _2 = _1 != 0B;
  D.3630 = (int) _2;
  goto <D.3631>;
  <D.3631>:
  return D.3630;
}



;; Function f_bound (f_bound, funcdef_no=1, decl_uid=3612, cgraph_uid=2, symbol_order=1)

__attribute__((access ("^0[4]", )))
int f_bound (const int * a, int i)
{
  int D.3632;

  i.0_1 = (unsigned int) i;
  _2 = (long unsigned int) i.0_1;
  _3 = _2 & 3;
  _4 = _3 * 4;
  _5 = a + _4;
  D.3632 = *_5;
  goto <D.3633>;
  <D.3633>:
  return D.3632;
}



;; Function f_vla (f_vla, funcdef_no=2, decl_uid=3616, cgraph_uid=3, symbol_order=2)

__attribute__((access ("^1[$],$0", )))
int f_vla (int n, int * a)
{
  int D.3635;
  int n.1;

  n.1 = n;
  _1 = (long unsigned int) n;
  _2 = _1 * 4;
  _3 = _2 + 18446744073709551612;
  _4 = a + _3;
  D.3635 = *_4;
  goto <D.3636>;
  <D.3636>:
  return D.3635;
}



;; Function f_fmt (f_fmt, funcdef_no=3, decl_uid=3619, cgraph_uid=4, symbol_order=3)

__attribute__((format (printf, 1, 2)))
void f_fmt (const char * fmt)
{
  _1 = *fmt;
  _2 = (int) _1;
  use (_2);
  return;
}



;; Function f_nn (f_nn, funcdef_no=4, decl_uid=3622, cgraph_uid=5, symbol_order=4)

__attribute__((noinline))
__attribute__((nonnull (1)))
int f_nn (const int * p)
{
  int D.3637;

  _1 = *p;
  D.3637 = _1 + 1;
  goto <D.3638>;
  <D.3638>:
  return D.3637;
}



;; Function main (main, funcdef_no=5, decl_uid=3626, cgraph_uid=6, symbol_order=5)

int main (int argc, char * * argv)
{
  int x;
  int D.3639;

  x = 3;
  _1 = f_nn (&x);
  _2 = f_arr (argc, argv);
  D.3639 = _1 + _2;
  goto <D.3641>;
  <D.3641>:
  x = {CLOBBER(eol)};
  goto <D.3640>;
  D.3639 = 0;
  goto <D.3640>;
  <D.3640>:
  return D.3639;
}


