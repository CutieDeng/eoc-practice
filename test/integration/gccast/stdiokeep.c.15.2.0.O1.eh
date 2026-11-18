
;; Function f_used (f_used, funcdef_no=1, decl_uid=4910, cgraph_uid=2, symbol_order=1)

int f_used (struct FILE * f)
{
  int D.4936;

  D.4936 = fprintf (f, "abc");
  goto <D.4937>;
  <D.4937>:
  return D.4936;
}



;; Function f_args (f_args, funcdef_no=2, decl_uid=4914, cgraph_uid=3, symbol_order=2)

void f_args (struct FILE * f, int x)
{
  fprintf (f, "%d\n", x);
  return;
}



;; Function f_pct (f_pct, funcdef_no=3, decl_uid=4917, cgraph_uid=4, symbol_order=3)

void f_pct (struct FILE * f)
{
  fprintf (f, "100%%\n");
  return;
}



;; Function f_err (f_err, funcdef_no=4, decl_uid=4920, cgraph_uid=5, symbol_order=4)

void f_err ()
{
  __stderrp.0_1 = __stderrp;
  fprintf (__stderrp.0_1, "err: %s\n", "x");
  return;
}



;; Function f_s_two (f_s_two, funcdef_no=5, decl_uid=4924, cgraph_uid=6, symbol_order=5)

void f_s_two (struct FILE * f, const char * s)
{
  fprintf (f, "%s", s, 1);
  return;
}



;; Function p_s (p_s, funcdef_no=6, decl_uid=4927, cgraph_uid=7, symbol_order=6)

void p_s ()
{
  printf ("%s", "abc");
  return;
}



;; Function p_nonl (p_nonl, funcdef_no=7, decl_uid=4930, cgraph_uid=8, symbol_order=7)

void p_nonl ()
{
  printf ("hello");
  return;
}



;; Function p_used (p_used, funcdef_no=8, decl_uid=4933, cgraph_uid=9, symbol_order=8)

int p_used ()
{
  int D.4938;

  D.4938 = printf ("hello\n");
  goto <D.4939>;
  <D.4939>:
  return D.4938;
}


