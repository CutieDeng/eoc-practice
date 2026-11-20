
;; Function f_arr (f_arr, funcdef_no=3, decl_uid=4854, cgraph_uid=4, symbol_order=6)

void f_arr (int * p)
{
  int l[4];

  <bb 2> [local count: 1073741824]:
  arr4 (&l, &g4);
  arr4 (&MEM <int[8]> [(void *)&g8 + 4B], p_3(D));
  arr4 (p_3(D), p_3(D));
  sink (&l);
  l ={v} {CLOBBER(eol)};
  return;

}



;; Function f_static (f_static, funcdef_no=4, decl_uid=4858, cgraph_uid=5, symbol_order=7)

void f_static (int n)
{
  int * m;
  long unsigned int _1;
  long unsigned int _2;

  <bb 2> [local count: 1073741824]:
  _1 = (long unsigned int) n_3(D);
  _2 = _1 * 4;
  m_6 = malloc (_2);
  arrs (n_3(D), m_6);
  arrs (n_3(D), &g8);
  vla (n_3(D), m_6);
  vla (3, &MEM <int[8]> [(void *)&g8 + 8B]);
  unb (m_6);
  free (m_6);
  return;

}



;; Function f_attr (f_attr, funcdef_no=5, decl_uid=4863, cgraph_uid=6, symbol_order=8)

void f_attr (int c, const char * s)
{
  char * _1;
  char * iftmp.0_2;

  <bb 2> [local count: 1073741824]:
  if (c_3(D) != 0)
    goto <bb 4>; [50.00%]
  else
    goto <bb 3>; [50.00%]

  <bb 3> [local count: 536870913]:

  <bb 4> [local count: 1073741824]:
  # iftmp.0_2 = PHI <&MEM <char[32]> [(void *)&gbuf + 4B](2), &MEM <char[32]> [(void *)&gbuf + 12B](3)>
  rd (iftmp.0_2, 8);
  wr (1, iftmp.0_2);
  rw (iftmp.0_2, 4, s_7(D));
  _1 = iftmp.0_2 + 1;
  rw (&gbuf, c_3(D), _1);
  none (iftmp.0_2);
  none (0B);
  rd (0B, 0);
  return;

}



;; Function f_ind (f_ind, funcdef_no=6, decl_uid=4868, cgraph_uid=7, symbol_order=9)

void f_ind (void (*arrfn) (int *, int *) fp, int * q)
{
  int * _1;

  <bb 2> [local count: 1073741824]:
  fp_3(D) (&g4, q_4(D));
  _1 = q_4(D) + 8;
  fp_3(D) (q_4(D), _1);
  return;

}



;; Function f_ind2 (f_ind2, funcdef_no=7, decl_uid=4873, cgraph_uid=8, symbol_order=10)

void f_ind2 (void (*<T7c8>) (const void *, long unsigned int) fp, const char * s, int c)
{
  const char * iftmp.1_1;

  <bb 2> [local count: 1073741824]:
  if (c_2(D) != 0)
    goto <bb 4>; [50.00%]
  else
    goto <bb 3>; [50.00%]

  <bb 3> [local count: 536870913]:

  <bb 4> [local count: 1073741824]:
  # iftmp.1_1 = PHI <s_3(D)(2), &MEM <char[32]> [(void *)&gbuf + 2B](3)>
  fp_5(D) (iftmp.1_1, 4);
  fp_5(D) (&MEM <char[32]> [(void *)&gbuf + 2B], 8);
  fp_5(D) (s_3(D), 1);
  return;

}



;; Function f_str (f_str, funcdef_no=8, decl_uid=4879, cgraph_uid=9, symbol_order=11)

void f_str (char * d, const char * s, long unsigned int n)
{
  char * t;
  long unsigned int _1;
  int _3;

  <bb 2> [local count: 1073741824]:
  t_7 = malloc (n_5(D));
  _1 = strlen (s_8(D));
  rd (s_8(D), _1);
  rd (t_7, n_5(D));
  __builtin_memcpy (d_11(D), t_7, n_5(D));
  _3 = (int) n_5(D);
  rw (d_11(D), _3, t_7);
  free (t_7);
  return;

}


