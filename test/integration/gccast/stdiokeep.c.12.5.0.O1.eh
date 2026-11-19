
;; Function f_used (f_used, funcdef_no=1, decl_uid=4053, cgraph_uid=2, symbol_order=1)

int f_used (struct FILE * f)
{
  int D.4089;

  D.4089 = fprintf (f, "abc");
  goto <D.4090>;
  <D.4090>:
  return D.4089;
}



;; Function f_args (f_args, funcdef_no=2, decl_uid=4057, cgraph_uid=3, symbol_order=2)

void f_args (struct FILE * f, int x)
{
  fprintf (f, "%d\n", x);
  return;
}



;; Function f_pct (f_pct, funcdef_no=3, decl_uid=4060, cgraph_uid=4, symbol_order=3)

void f_pct (struct FILE * f)
{
  fprintf (f, "100%%\n");
  return;
}



;; Function f_err (f_err, funcdef_no=4, decl_uid=4063, cgraph_uid=5, symbol_order=4)

void f_err ()
{
  __stderrp.0_1 = __stderrp;
  fprintf (__stderrp.0_1, "err: %s\n", "x");
  return;
}



;; Function f_s_two (f_s_two, funcdef_no=5, decl_uid=4067, cgraph_uid=6, symbol_order=5)

void f_s_two (struct FILE * f, const char * s)
{
  fprintf (f, "%s", s, 1);
  return;
}



;; Function p_s (p_s, funcdef_no=6, decl_uid=4070, cgraph_uid=7, symbol_order=6)

void p_s ()
{
  printf ("%s", "abc");
  return;
}



;; Function p_nonl (p_nonl, funcdef_no=7, decl_uid=4073, cgraph_uid=8, symbol_order=7)

void p_nonl ()
{
  printf ("hello");
  return;
}



;; Function p_used (p_used, funcdef_no=8, decl_uid=4076, cgraph_uid=9, symbol_order=8)

int p_used ()
{
  int D.4091;

  D.4091 = printf ("hello\n");
  goto <D.4092>;
  <D.4092>:
  return D.4091;
}



;; Function f_rng (f_rng, funcdef_no=9, decl_uid=4080, cgraph_uid=10, symbol_order=9)

void f_rng (struct FILE * f, long int t)
{
  if (t > 0) goto <D.4093>; else goto <D.4094>;
  <D.4093>:
  fprintf (f, "%ld\n", t);
  <D.4094>:
  return;
}



;; Function f_arr (f_arr, funcdef_no=10, decl_uid=4085, cgraph_uid=11, symbol_order=10)

void f_arr (struct FILE * f)
{
  char b[16];

  fill (&b);
  fprintf (f, "%s\n", &b);
  b = {CLOBBER(eol)};
  return;
}


