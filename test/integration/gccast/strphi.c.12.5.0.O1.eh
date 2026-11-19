
;; Function f_phi (f_phi, funcdef_no=1, decl_uid=4057, cgraph_uid=2, symbol_order=1)

void f_phi (int k, int j)
{
  const char * q;
  const char * p;
  char * iftmp.3;
  const char * iftmp.2;
  char * iftmp.1;
  const char * iftmp.0;

  p = name (k);
  if (p != 0B) goto <D.4063>; else goto <D.4064>;
  <D.4063>:
  iftmp.0 = p;
  goto <D.4065>;
  <D.4064>:
  iftmp.0 = "?";
  <D.4065>:
  printf ("x=(%s)\n", iftmp.0);
  if (k != 0) goto <D.4067>; else goto <D.4068>;
  <D.4067>:
  iftmp.1 = "ab";
  goto <D.4069>;
  <D.4068>:
  iftmp.1 = "cdef";
  <D.4069>:
  printf ("y=(%s)\n", iftmp.1);
  if (k > 3) goto <D.4071>; else goto <D.4072>;
  <D.4071>:
  iftmp.2 = name (1);
  goto <D.4073>;
  <D.4072>:
  iftmp.2 = name (2);
  <D.4073>:
  q = iftmp.2;
  printf ("z=%s\n", q);
  if (j > 5) goto <D.4075>; else goto <D.4076>;
  <D.4075>:
  iftmp.3 = &buf;
  goto <D.4077>;
  <D.4076>:
  iftmp.3 = "longer one";
  <D.4077>:
  printf ("w=%s\n", iftmp.3);
  return;
}


