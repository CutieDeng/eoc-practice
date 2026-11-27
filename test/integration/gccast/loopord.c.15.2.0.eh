
;; Function f (f, funcdef_no=0, decl_uid=4470, cgraph_uid=1, symbol_order=0)

void f (int n, int m, int c)
{
  int q;
  int j;
  int i;
  int k;

  if (c != 0) goto <D.4489>; else goto <D.4490>;
  <D.4489>:
  k = 2;
  goto <D.4491>;
  <D.4490>:
  k = 1;
  <D.4491>:
  use (k);
  if (k == 1) goto <D.4492>; else goto <D.4493>;
  <D.4492>:
  i = 0;
  goto <D.4479>;
  <D.4478>:
  use (i);
  i = i + 1;
  <D.4479>:
  if (i < n) goto <D.4478>; else goto <D.4476>;
  <D.4476>:
  goto <D.4494>;
  <D.4493>:
  j = 0;
  goto <D.4483>;
  <D.4482>:
  use2 (j);
  j = j + 1;
  <D.4483>:
  if (j < m) goto <D.4482>; else goto <D.4480>;
  <D.4480>:
  <D.4494>:
  q = get ();
  goto <D.4487>;
  <D.4486>:
  use (q);
  q = get ();
  <D.4487>:
  if (q != 0) goto <D.4486>; else goto <D.4484>;
  <D.4484>:
  return;
}


