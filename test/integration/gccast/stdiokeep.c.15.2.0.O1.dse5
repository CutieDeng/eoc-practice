
;; Function f_used (f_used, funcdef_no=1, decl_uid=4910, cgraph_uid=2, symbol_order=1)

int f_used (struct FILE * f)
{
  int _4;

  <bb 2> [local count: 1073741824]:
  _4 = fprintf (f_2(D), "abc");
  return _4;

}



;; Function f_args (f_args, funcdef_no=2, decl_uid=4914, cgraph_uid=3, symbol_order=2)

void f_args (struct FILE * f, int x)
{
  <bb 2> [local count: 1073741824]:
  fprintf (f_2(D), "%d\n", x_3(D));
  return;

}



;; Function f_pct (f_pct, funcdef_no=3, decl_uid=4917, cgraph_uid=4, symbol_order=3)

void f_pct (struct FILE * f)
{
  <bb 2> [local count: 1073741824]:
  fprintf (f_2(D), "100%%\n");
  return;

}



;; Function f_err (f_err, funcdef_no=4, decl_uid=4920, cgraph_uid=5, symbol_order=4)

void f_err ()
{
  struct FILE * __stderrp.0_1;

  <bb 2> [local count: 1073741824]:
  __stderrp.0_1 = __stderrp;
  fprintf (__stderrp.0_1, "err: %s\n", "x");
  return;

}



;; Function f_s_two (f_s_two, funcdef_no=5, decl_uid=4924, cgraph_uid=6, symbol_order=5)

void f_s_two (struct FILE * f, const char * s)
{
  <bb 2> [local count: 1073741824]:
  fprintf (f_2(D), "%s", s_3(D), 1);
  return;

}



;; Function p_s (p_s, funcdef_no=6, decl_uid=4927, cgraph_uid=7, symbol_order=6)

void p_s ()
{
  <bb 2> [local count: 1073741824]:
  printf ("%s", "abc");
  return;

}



;; Function p_nonl (p_nonl, funcdef_no=7, decl_uid=4930, cgraph_uid=8, symbol_order=7)

void p_nonl ()
{
  <bb 2> [local count: 1073741824]:
  printf ("hello");
  return;

}



;; Function p_used (p_used, funcdef_no=8, decl_uid=4933, cgraph_uid=9, symbol_order=8)

int p_used ()
{
  int _3;

  <bb 2> [local count: 1073741824]:
  _3 = printf ("hello\n");
  return _3;

}



;; Function f_rng (f_rng, funcdef_no=9, decl_uid=4937, cgraph_uid=10, symbol_order=9)

void f_rng (struct FILE * f, long int t)
{
  <bb 2> [local count: 1073741824]:
  if (t_2(D) > 0)
    goto <bb 3>; [41.48%]
  else
    goto <bb 4>; [58.52%]

  <bb 3> [local count: 445388112]:
  fprintf (f_4(D), "%ld\n", t_2(D));

  <bb 4> [local count: 1073741824]:
  return;

}



;; Function f_arr (f_arr, funcdef_no=10, decl_uid=4942, cgraph_uid=11, symbol_order=10)

void f_arr (struct FILE * f)
{
  char b[16];

  <bb 2> [local count: 1073741824]:
  fill (&b);
  fprintf (f_3(D), "%s\n", &b);
  b ={v} {CLOBBER(eos)};
  return;

}


