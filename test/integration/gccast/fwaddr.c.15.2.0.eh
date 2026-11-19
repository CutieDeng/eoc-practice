
;; Function f_find (f_find, funcdef_no=0, decl_uid=4470, cgraph_uid=1, symbol_order=0)

int f_find (int key, struct E * tab_out)
{
  struct E * e;
  int i;
  int j;
  struct E tab[4];
  int D.4493;

  j = 0;
  goto <D.4479>;
  <D.4478>:
  _1 = j * 3;
  tab[j].k = _1;
  tab[j].a = 0B;
  j = j + 1;
  <D.4479>:
  if (j <= 3) goto <D.4478>; else goto <D.4476>;
  <D.4476>:
  use (&tab);
  i = 0;
  goto <D.4483>;
  <D.4482>:
  e = &tab[i];
  _2 = e->k;
  if (key == _2) goto <D.4491>; else goto <D.4492>;
  <D.4491>:
  *tab_out = *e;
  D.4493 = i;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4495>;
  <D.4492>:
  i = i + 1;
  <D.4483>:
  if (i <= 3) goto <D.4482>; else goto <D.4480>;
  <D.4480>:
  D.4493 = -1;
  goto <D.4495>;
  <D.4495>:
  tab = {CLOBBER(eos)};
  goto <D.4494>;
  <D.4494>:
  return D.4493;
}



;; Function f_store (f_store, funcdef_no=1, decl_uid=4486, cgraph_uid=2, symbol_order=1)

void f_store (int i, int x)
{
  int * p;
  int v[8];

  _1 = i & 7;
  p = &v[_1];
  *p = x;
  use (&v);
  v = {CLOBBER(eos)};
  return;
}


