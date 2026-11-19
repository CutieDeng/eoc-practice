
;; Function f_log (f_log, funcdef_no=0, decl_uid=3622, cgraph_uid=1, symbol_order=0)

void f_log (int x, const char * s, const char * fmt)
{
  mylog (0B, 16, "plain text\n");
  mylog (0B, 16, "x=%d s=%s\n", x, s);
  mylog (0B, 16, "%c%%\n", x);
  mylog (0B, 16, fmt, x);
  return;
}



;; Function f_count (f_count, funcdef_no=1, decl_uid=3626, cgraph_uid=2, symbol_order=1)

int f_count (int x, unsigned char c)
{
  int d;
  int b;
  int a;
  int D.3637;

  a = mycount ("abc");
  b = mycount ("%d", x);
  _1 = (int) c;
  d = mycount ("%u", _1);
  use (a);
  use (b);
  D.3637 = d;
  goto <D.3638>;
  <D.3638>:
  return D.3637;
}



;; Function f_skip (f_skip, funcdef_no=2, decl_uid=3634, cgraph_uid=3, symbol_order=2)

void f_skip (const char * fmt, char * ap, int * p)
{
  myvlog ("%d\n", ap);
  myscan ("%d", p);
  return;
}


