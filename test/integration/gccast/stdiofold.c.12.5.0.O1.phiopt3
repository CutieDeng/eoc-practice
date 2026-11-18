
;; Function f_plain (f_plain, funcdef_no=1, decl_uid=4053, cgraph_uid=2, symbol_order=1)

void f_plain (struct FILE * f)
{
  <bb 2> [local count: 1073741824]:
  __builtin_fwrite ("hello\n", 1, 6, f_2(D));
  return;

}



;; Function f_one (f_one, funcdef_no=2, decl_uid=4056, cgraph_uid=3, symbol_order=2)

void f_one (struct FILE * f)
{
  <bb 2> [local count: 1073741824]:
  __builtin_fputc (120, f_2(D));
  return;

}



;; Function f_empty (f_empty, funcdef_no=3, decl_uid=4060, cgraph_uid=4, symbol_order=3)

void f_empty (struct FILE * f, int n)
{
  <bb 2> [local count: 1073741824]:
  if (n_2(D) != 0)
    goto <bb 3>; [33.00%]
  else
    goto <bb 4>; [67.00%]

  <bb 3> [local count: 354334800]:
  __builtin_fputc (110, f_4(D));

  <bb 4> [local count: 1073741824]:
  return;

}



;; Function f_s (f_s, funcdef_no=4, decl_uid=4064, cgraph_uid=5, symbol_order=4)

void f_s (struct FILE * f, const char * s)
{
  <bb 2> [local count: 1073741824]:
  __builtin_fputs (s_2(D), f_3(D));
  return;

}



;; Function f_s_cst (f_s_cst, funcdef_no=5, decl_uid=4067, cgraph_uid=6, symbol_order=5)

void f_s_cst (struct FILE * f)
{
  <bb 2> [local count: 1073741824]:
  __builtin_fwrite ("abc", 1, 3, f_2(D));
  return;

}



;; Function f_c (f_c, funcdef_no=6, decl_uid=4071, cgraph_uid=7, symbol_order=6)

void f_c (struct FILE * f, int c)
{
  <bb 2> [local count: 1073741824]:
  __builtin_fputc (c_2(D), f_3(D));
  return;

}



;; Function f_fputs (f_fputs, funcdef_no=7, decl_uid=4074, cgraph_uid=8, symbol_order=7)

void f_fputs (struct FILE * f)
{
  <bb 2> [local count: 1073741824]:
  __builtin_fwrite ("ab", 1, 2, f_2(D));
  __builtin_fputc (122, f_2(D));
  return;

}



;; Function f_err (f_err, funcdef_no=8, decl_uid=4077, cgraph_uid=9, symbol_order=8)

void f_err ()
{
  struct FILE * __stderrp.0_1;

  <bb 2> [local count: 1073741824]:
  __stderrp.0_1 = __stderrp;
  __builtin_fwrite ("err\n", 1, 4, __stderrp.0_1);
  return;

}



;; Function p_plain (p_plain, funcdef_no=9, decl_uid=4080, cgraph_uid=10, symbol_order=9)

void p_plain ()
{
  <bb 2> [local count: 1073741824]:
  __builtin_puts (&"hello"[0]);
  return;

}



;; Function p_one (p_one, funcdef_no=10, decl_uid=4083, cgraph_uid=11, symbol_order=10)

void p_one ()
{
  <bb 2> [local count: 1073741824]:
  __builtin_putchar (120);
  return;

}



;; Function p_nl (p_nl, funcdef_no=11, decl_uid=4086, cgraph_uid=12, symbol_order=11)

void p_nl ()
{
  <bb 2> [local count: 1073741824]:
  __builtin_putchar (10);
  return;

}



;; Function p_s_nl (p_s_nl, funcdef_no=12, decl_uid=4089, cgraph_uid=13, symbol_order=12)

void p_s_nl (const char * s)
{
  <bb 2> [local count: 1073741824]:
  __builtin_puts (s_2(D));
  return;

}



;; Function p_c (p_c, funcdef_no=13, decl_uid=4092, cgraph_uid=14, symbol_order=13)

void p_c (int c)
{
  <bb 2> [local count: 1073741824]:
  __builtin_putchar (c_2(D));
  return;

}



;; Function p_loop (p_loop, funcdef_no=14, decl_uid=4095, cgraph_uid=15, symbol_order=14)

int p_loop (int n)
{
  int i;

  <bb 2> [local count: 118111600]:
  if (n_4(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 3> [local count: 955630225]:
  # i_9 = PHI <i_6(3), 0(2)>
  __builtin_puts (&"row"[0]);
  i_6 = i_9 + 1;
  if (n_4(D) > i_6)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 4> [local count: 118111600]:
  # i_10 = PHI <i_6(3), 0(2)>
  return i_10;

}


