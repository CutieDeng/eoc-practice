
;; Function f_plain (f_plain, funcdef_no=1, decl_uid=4053, cgraph_uid=2, symbol_order=1)

void f_plain (struct FILE * f)
{
  __builtin_fwrite ("hello\n", 1, 6, f);
  return;
}



;; Function f_one (f_one, funcdef_no=2, decl_uid=4056, cgraph_uid=3, symbol_order=2)

void f_one (struct FILE * f)
{
  __builtin_fputc (120, f);
  return;
}



;; Function f_empty (f_empty, funcdef_no=3, decl_uid=4060, cgraph_uid=4, symbol_order=3)

void f_empty (struct FILE * f, int n)
{
  GIMPLE_NOP
  if (n != 0) goto <D.4103>; else goto <D.4104>;
  <D.4103>:
  __builtin_fputc (110, f);
  <D.4104>:
  return;
}



;; Function f_s (f_s, funcdef_no=4, decl_uid=4064, cgraph_uid=5, symbol_order=4)

void f_s (struct FILE * f, const char * s)
{
  __builtin_fputs (s, f);
  return;
}



;; Function f_s_cst (f_s_cst, funcdef_no=5, decl_uid=4067, cgraph_uid=6, symbol_order=5)

void f_s_cst (struct FILE * f)
{
  __builtin_fwrite ("abc", 1, 3, f);
  return;
}



;; Function f_c (f_c, funcdef_no=6, decl_uid=4071, cgraph_uid=7, symbol_order=6)

void f_c (struct FILE * f, int c)
{
  __builtin_fputc (c, f);
  return;
}



;; Function f_fputs (f_fputs, funcdef_no=7, decl_uid=4074, cgraph_uid=8, symbol_order=7)

void f_fputs (struct FILE * f)
{
  __builtin_fwrite ("ab", 1, 2, f);
  GIMPLE_NOP
  __builtin_fputc (122, f);
  return;
}



;; Function f_err (f_err, funcdef_no=8, decl_uid=4077, cgraph_uid=9, symbol_order=8)

void f_err ()
{
  __stderrp.0_1 = __stderrp;
  __builtin_fwrite ("err\n", 1, 4, __stderrp.0_1);
  return;
}



;; Function p_plain (p_plain, funcdef_no=9, decl_uid=4080, cgraph_uid=10, symbol_order=9)

void p_plain ()
{
  __builtin_puts (&"hello"[0]);
  return;
}



;; Function p_one (p_one, funcdef_no=10, decl_uid=4083, cgraph_uid=11, symbol_order=10)

void p_one ()
{
  __builtin_putchar (120);
  return;
}



;; Function p_nl (p_nl, funcdef_no=11, decl_uid=4086, cgraph_uid=12, symbol_order=11)

void p_nl ()
{
  __builtin_putchar (10);
  return;
}



;; Function p_s_nl (p_s_nl, funcdef_no=12, decl_uid=4089, cgraph_uid=13, symbol_order=12)

void p_s_nl (const char * s)
{
  __builtin_puts (s);
  return;
}



;; Function p_c (p_c, funcdef_no=13, decl_uid=4092, cgraph_uid=14, symbol_order=13)

void p_c (int c)
{
  __builtin_putchar (c);
  return;
}



;; Function p_loop (p_loop, funcdef_no=14, decl_uid=4095, cgraph_uid=15, symbol_order=14)

int p_loop (int n)
{
  int i;
  int D.4105;

  i = 0;
  goto <D.4101>;
  <D.4100>:
  __builtin_puts (&"row"[0]);
  i = i + 1;
  <D.4101>:
  if (i < n) goto <D.4100>; else goto <D.4098>;
  <D.4098>:
  D.4105 = i;
  goto <D.4106>;
  <D.4106>:
  return D.4105;
}


