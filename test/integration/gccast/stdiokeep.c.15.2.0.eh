
;; Function f_used (f_used, funcdef_no=1, decl_uid=4910, cgraph_uid=2, symbol_order=1)

int f_used (struct FILE * f)
{
  int D.4946;

  D.4946 = fprintf (f, "abc");
  goto <D.4947>;
  <D.4947>:
  return D.4946;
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
  int D.4948;

  D.4948 = printf ("hello\n");
  goto <D.4949>;
  <D.4949>:
  return D.4948;
}



;; Function f_rng (f_rng, funcdef_no=9, decl_uid=4937, cgraph_uid=10, symbol_order=9)

void f_rng (struct FILE * f, long int t)
{
  if (t > 0) goto <D.4950>; else goto <D.4951>;
  <D.4950>:
  fprintf (f, "%ld\n", t);
  <D.4951>:
  return;
}



;; Function f_arr (f_arr, funcdef_no=10, decl_uid=4942, cgraph_uid=11, symbol_order=10)

void f_arr (struct FILE * f)
{
  char b[16];

  fill (&b);
  fprintf (f, "%s\n", &b);
  b = {CLOBBER(eos)};
  return;
}


