
;; Function f_phi (f_phi, funcdef_no=1, decl_uid=4914, cgraph_uid=2, symbol_order=1)

void f_phi (int k, int j)
{
  const char * q;
  const char * p;
  char * iftmp.2;
  char * iftmp.1;
  const char * iftmp.0;

  p = name (k);
  if (p != 0B) goto <D.4920>; else goto <D.4921>;
  <D.4920>:
  iftmp.0 = p;
  goto <D.4922>;
  <D.4921>:
  iftmp.0 = "?";
  <D.4922>:
  printf ("x=(%s)\n", iftmp.0);
  if (k != 0) goto <D.4924>; else goto <D.4925>;
  <D.4924>:
  iftmp.1 = "ab";
  goto <D.4926>;
  <D.4925>:
  iftmp.1 = "cdef";
  <D.4926>:
  printf ("y=(%s)\n", iftmp.1);
  if (k > 3) goto <D.4927>; else goto <D.4928>;
  <D.4927>:
  q = name (1);
  goto <D.4929>;
  <D.4928>:
  q = name (2);
  <D.4929>:
  printf ("z=%s\n", q);
  if (j > 5) goto <D.4931>; else goto <D.4932>;
  <D.4931>:
  iftmp.2 = &buf;
  goto <D.4933>;
  <D.4932>:
  iftmp.2 = "longer one";
  <D.4933>:
  printf ("w=%s\n", iftmp.2);
  return;
}


