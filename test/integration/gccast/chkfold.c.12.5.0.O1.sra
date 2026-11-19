
;; Function f1 (f1, funcdef_no=1, decl_uid=3611, cgraph_uid=2, symbol_order=1)

void f1 (long int a)
{
  char b[32];

  <bb 2> [local count: 1073741824]:
  if (a_3(D) == -1)
    goto <bb 3>; [34.00%]
  else
    goto <bb 4>; [66.00%]

  <bb 3> [local count: 365072224]:
  __builtin_snprintf (&b, 32, "NONE");
  goto <bb 5>; [100.00%]

  <bb 4> [local count: 708669601]:
  __builtin_snprintf (&b, 32, "%ld", a_3(D));

  <bb 5> [local count: 1073741824]:
  use (&b);
  b ={v} {CLOBBER(eol)};
  return;

}



;; Function f2 (f2, funcdef_no=2, decl_uid=3616, cgraph_uid=3, symbol_order=2)

void f2 (long int a, long int c)
{
  char d[32];
  char b[32];

  <bb 2> [local count: 1073741824]:
  if (a_4(D) == -1)
    goto <bb 3>; [34.00%]
  else
    goto <bb 4>; [66.00%]

  <bb 3> [local count: 365072224]:
  __builtin_snprintf (&b, 32, "NONE");
  goto <bb 5>; [100.00%]

  <bb 4> [local count: 708669601]:
  __builtin_snprintf (&b, 32, "%ld", a_4(D));

  <bb 5> [local count: 1073741824]:
  use (&b);
  if (c_7(D) == -1)
    goto <bb 6>; [34.00%]
  else
    goto <bb 7>; [66.00%]

  <bb 6> [local count: 365072224]:
  __builtin_snprintf (&d, 32, "NONE");
  goto <bb 8>; [100.00%]

  <bb 7> [local count: 708669601]:
  __builtin_snprintf (&d, 32, "%ld", c_7(D));

  <bb 8> [local count: 1073741824]:
  use (&d);
  b ={v} {CLOBBER(eol)};
  d ={v} {CLOBBER(eol)};
  return;

}



;; Function f3 (f3, funcdef_no=3, decl_uid=3621, cgraph_uid=4, symbol_order=3)

void f3 (char * p)
{
  <bb 2> [local count: 1073741824]:
  __builtin_snprintf (p_2(D), 8, "x");
  return;

}



;; Function f4 (f4, funcdef_no=4, decl_uid=3625, cgraph_uid=5, symbol_order=4)

void f4 (char * p, int n)
{
  <bb 2> [local count: 1073741824]:
  __builtin___snprintf_chk (p_2(D), 16, 1, 8, "%d", n_3(D));
  return;

}


