
;; Function f_arr (f_arr, funcdef_no=0, decl_uid=4465, cgraph_uid=1, symbol_order=0)

__attribute__((access ("^1[ ]", )))
int f_arr (int argc, char * * argv)
{
  char * _1;
  _Bool _2;
  int _7;

  <bb 2> [local count: 1073741824]:
  use (argc_4(D));
  _1 = *argv_6(D);
  _2 = _1 != 0B;
  _7 = (int) _2;
  return _7;

}



;; Function f_bound (f_bound, funcdef_no=1, decl_uid=4469, cgraph_uid=2, symbol_order=1)

__attribute__((access ("^0[4]", )))
int f_bound (const int * a, int i)
{
  long unsigned int _1;
  long unsigned int _2;
  const int * _3;
  int _7;
  int _8;
  unsigned int _9;

  <bb 2> [local count: 1073741824]:
  _8 = i_4(D) & 3;
  _9 = (unsigned int) _8;
  _1 = (long unsigned int) _9;
  _2 = _1 * 4;
  _3 = a_5(D) + _2;
  _7 = *_3;
  return _7;

}



;; Function f_vla (f_vla, funcdef_no=2, decl_uid=4473, cgraph_uid=3, symbol_order=2)

__attribute__((access ("^1[$],$0", )))
int f_vla (int n, int * a)
{
  long unsigned int _1;
  sizetype _2;
  int * _3;
  long unsigned int _5;
  int _8;

  <bb 2> [local count: 1073741824]:
  _1 = (long unsigned int) n_4(D);
  _5 = _1 + 18446744073709551615;
  _2 = _5 * 4;
  _3 = a_6(D) + _2;
  _8 = *_3;
  return _8;

}



;; Function f_fmt (f_fmt, funcdef_no=3, decl_uid=4476, cgraph_uid=4, symbol_order=3)

__attribute__((format (0 printf, 1, 2)))
void f_fmt (const char * fmt)
{
  char _1;
  int _2;

  <bb 2> [local count: 1073741824]:
  _1 = *fmt_4(D);
  _2 = (int) _1;
  use (_2);
  return;

}



;; Function f_nn (f_nn, funcdef_no=4, decl_uid=4479, cgraph_uid=5, symbol_order=4)

__attribute__((noinline))
__attribute__((nonnull (1)))
int f_nn (const int * p)
{
  int _1;
  int _4;

  <bb 2> [local count: 1073741824]:
  _1 = *p_3(D);
  _4 = _1 + 1;
  return _4;

}



;; Function main (main, funcdef_no=5, decl_uid=4483, cgraph_uid=6, symbol_order=5) (executed once)

int main (int argc, char * * argv)
{
  int x;
  int _1;
  int _8;
  char * _10;
  _Bool _11;
  int _12;

  <bb 2> [local count: 1073741824]:
  x = 3;
  _1 = f_nn (&x);
  use (argc_5(D));
  _10 = *argv_6(D);
  _11 = _10 != 0B;
  _12 = (int) _11;
  _8 = _1 + _12;
  x ={v} {CLOBBER(eos)};
  return _8;

}


