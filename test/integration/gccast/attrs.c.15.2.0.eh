
;; Function f_arr (f_arr, funcdef_no=0, decl_uid=4465, cgraph_uid=1, symbol_order=0)

__attribute__((access ("^1[ ]", )))
int f_arr (int argc, char * * argv)
{
  int D.4487;

  use (argc);
  _1 = *argv;
  _2 = _1 != 0B;
  D.4487 = (int) _2;
  goto <D.4488>;
  <D.4488>:
  return D.4487;
}



;; Function f_bound (f_bound, funcdef_no=1, decl_uid=4469, cgraph_uid=2, symbol_order=1)

__attribute__((access ("^0[4]", )))
int f_bound (const int * a, int i)
{
  int D.4489;

  i.0_1 = (unsigned int) i;
  _2 = (long unsigned int) i.0_1;
  _3 = _2 & 3;
  _4 = _3 * 4;
  _5 = a + _4;
  D.4489 = *_5;
  goto <D.4490>;
  <D.4490>:
  return D.4489;
}



;; Function f_vla (f_vla, funcdef_no=2, decl_uid=4473, cgraph_uid=3, symbol_order=2)

__attribute__((access ("^1[$],$0", )))
int f_vla (int n, int * a)
{
  int D.4492;
  int n.1;

  n.1 = n;
  _1 = (long unsigned int) n;
  _2 = _1 * 4;
  _3 = _2 + 18446744073709551612;
  _4 = a + _3;
  D.4492 = *_4;
  goto <D.4493>;
  <D.4493>:
  return D.4492;
}



;; Function f_fmt (f_fmt, funcdef_no=3, decl_uid=4476, cgraph_uid=4, symbol_order=3)

__attribute__((format (0 printf, 1, 2)))
void f_fmt (const char * fmt)
{
  _1 = *fmt;
  _2 = (int) _1;
  use (_2);
  return;
}



;; Function f_nn (f_nn, funcdef_no=4, decl_uid=4479, cgraph_uid=5, symbol_order=4)

__attribute__((noinline))
__attribute__((nonnull (1)))
int f_nn (const int * p)
{
  int D.4494;

  _1 = *p;
  D.4494 = _1 + 1;
  goto <D.4495>;
  <D.4495>:
  return D.4494;
}



;; Function main (main, funcdef_no=5, decl_uid=4483, cgraph_uid=6, symbol_order=5)

int main (int argc, char * * argv)
{
  int x;
  int D.4496;

  x = 3;
  _1 = f_nn (&x);
  _2 = f_arr (argc, argv);
  D.4496 = _1 + _2;
  goto <D.4498>;
  <D.4498>:
  x = {CLOBBER(eos)};
  goto <D.4497>;
  D.4496 = 0;
  goto <D.4497>;
  <D.4497>:
  return D.4496;
}


