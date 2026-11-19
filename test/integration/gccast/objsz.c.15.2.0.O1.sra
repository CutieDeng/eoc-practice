
;; Function f_phi (f_phi, funcdef_no=3, decl_uid=5692, cgraph_uid=4, symbol_order=3)

void f_phi (int c)
{
  <bb 2> [local count: 1073741824]:
  if (c_6(D) != 0)
    goto <bb 4>; [50.00%]
  else
    goto <bb 3>; [50.00%]

  <bb 3> [local count: 536870912]:

  <bb 4> [local count: 1073741824]:
  use (24);
  use (16);
  use (28);
  use (20);
  return;

}



;; Function f_alloc (f_alloc, funcdef_no=4, decl_uid=5698, cgraph_uid=5, symbol_order=4)

void f_alloc (const char * s, long unsigned int n)
{
  char * d;
  char * v;
  char * z;
  char * r;
  char * m;

  <bb 2> [local count: 1073741824]:
  m_9 = malloc (24);
  r_12 = __builtin_memcpy (m_9, s_10(D), 20);
  use (21);
  sink (r_12);
  z_16 = calloc (3, 5);
  use (15);
  v_20 = malloc (n_18(D));
  use (18446744073709551615);
  d_23 = strdup ("hello");
  use (6);
  sink (z_16);
  sink (v_20);
  sink (d_23);
  return;

}



;; Function f_loop (f_loop, funcdef_no=5, decl_uid=5706, cgraph_uid=6, symbol_order=5)

long unsigned int f_loop (int n)
{
  int i;

  <bb 2> [local count: 118111600]:
  if (n_5(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 3> [local count: 955630224]:
  # i_7 = PHI <i_9(3), 0(2)>
  i_9 = i_7 + 1;
  if (n_5(D) > i_9)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 4> [local count: 118111600]:
  return 0;

}



;; Function f_flex (f_flex, funcdef_no=6, decl_uid=5717, cgraph_uid=7, symbol_order=6)

void f_flex (struct T * t, struct S * s)
{
  <bb 2> [local count: 1073741824]:
  use (18446744073709551615);
  use (8);
  use (18446744073709551615);
  use (6);
  return;

}



;; Function f_chk (f_chk, funcdef_no=7, decl_uid=5722, cgraph_uid=8, symbol_order=7)

void f_chk (char * dst, const char * src, long unsigned int n)
{
  <bb 2> [local count: 1073741824]:
  __builtin_memcpy (dst_2(D), src_4(D), n_5(D));
  __builtin___memcpy_chk (&MEM <char[32]> [(void *)&gbuf + 4B], src_4(D), n_5(D), 28);
  return;

}


