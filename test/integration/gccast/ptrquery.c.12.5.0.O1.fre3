
;; Function q1 (q1, funcdef_no=0, decl_uid=3621, cgraph_uid=1, symbol_order=0)

void q1 (char * d, const char * s)
{
  <bb 2> [local count: 1073741824]:
  strcpy (d_2(D), s_3(D));
  strcpy (d_2(D), s_3(D));
  return;

}



;; Function q2 (q2, funcdef_no=1, decl_uid=3627, cgraph_uid=2, symbol_order=1)

void q2 (char * a, char * b, int c, const char * s)
{
  char * iftmp.0_1;

  <bb 2> [local count: 1073741824]:
  if (c_2(D) != 0)
    goto <bb 4>; [50.00%]
  else
    goto <bb 3>; [50.00%]

  <bb 3> [local count: 536870913]:

  <bb 4> [local count: 1073741824]:
  # iftmp.0_1 = PHI <a_4(D)(2), b_3(D)(3)>
  strcpy (iftmp.0_1, s_6(D));
  return;

}



;; Function q3 (q3, funcdef_no=2, decl_uid=3631, cgraph_uid=3, symbol_order=2)

int q3 (const char * s)
{
  struct T t;
  int _6;

  <bb 2> [local count: 1073741824]:
  t.n = 1;
  strcpy (&t.name, s_3(D));
  use (&t.name);
  _6 = t.n;
  t ={v} {CLOBBER(eol)};
  return _6;

}



;; Function q4 (q4, funcdef_no=3, decl_uid=3635, cgraph_uid=4, symbol_order=3)

void q4 (const char * s)
{
  char * p;

  <bb 2> [local count: 1073741824]:
  p_4 = malloc (16);
  if (p_4 != 0B)
    goto <bb 3>; [99.96%]
  else
    goto <bb 4>; [0.04%]

  <bb 3> [local count: 1073312329]:
  strcpy (p_4, s_5(D));
  use (p_4);

  <bb 4> [local count: 1073741824]:
  return;

}



;; Function q5 (q5, funcdef_no=4, decl_uid=3639, cgraph_uid=5, symbol_order=4)

void q5 (const char * s)
{
  char buf[32];

  <bb 2> [local count: 1073741824]:
  strcpy (&buf, s_2(D));
  use (&buf);
  buf ={v} {CLOBBER(eol)};
  return;

}



;; Function q6 (q6, funcdef_no=5, decl_uid=3645, cgraph_uid=6, symbol_order=5)

void q6 (char * d, const char * s, size_t n)
{
  char * _1;
  const char * _2;

  <bb 2> [local count: 1073741824]:
  _1 = d_3(D) + 2;
  memcpy (_1, s_5(D), n_6(D));
  _2 = s_5(D) + 1;
  memcpy (d_3(D), _2, n_6(D));
  return;

}



;; Function q7 (q7, funcdef_no=6, decl_uid=3651, cgraph_uid=7, symbol_order=6)

void q7 (char * * pp, char * b, int c, const char * s)
{
  char * iftmp.1_1;
  char * iftmp.1_6;

  <bb 2> [local count: 1073741824]:
  if (c_2(D) != 0)
    goto <bb 3>; [50.00%]
  else
    goto <bb 4>; [50.00%]

  <bb 3> [local count: 536870913]:
  iftmp.1_6 = *pp_5(D);

  <bb 4> [local count: 1073741824]:
  # iftmp.1_1 = PHI <iftmp.1_6(3), b_3(D)(2)>
  strcpy (iftmp.1_1, s_7(D));
  return;

}


