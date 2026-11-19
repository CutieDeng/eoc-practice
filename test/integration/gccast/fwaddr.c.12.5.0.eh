
;; Function f_find (f_find, funcdef_no=0, decl_uid=3613, cgraph_uid=1, symbol_order=0)

int f_find (int key, struct E * tab_out)
{
  struct E * e;
  int i;
  int j;
  struct E tab[4];
  int D.3636;

  j = 0;
  goto <D.3622>;
  <D.3621>:
  _1 = j * 3;
  tab[j].k = _1;
  tab[j].a = 0B;
  j = j + 1;
  <D.3622>:
  if (j <= 3) goto <D.3621>; else goto <D.3619>;
  <D.3619>:
  use (&tab);
  i = 0;
  goto <D.3626>;
  <D.3625>:
  e = &tab[i];
  _2 = e->k;
  if (key == _2) goto <D.3634>; else goto <D.3635>;
  <D.3634>:
  *tab_out = *e;
  D.3636 = i;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3638>;
  <D.3635>:
  i = i + 1;
  <D.3626>:
  if (i <= 3) goto <D.3625>; else goto <D.3623>;
  <D.3623>:
  D.3636 = -1;
  goto <D.3638>;
  <D.3638>:
  tab = {CLOBBER(eol)};
  goto <D.3637>;
  <D.3637>:
  return D.3636;
}



;; Function f_store (f_store, funcdef_no=1, decl_uid=3629, cgraph_uid=2, symbol_order=1)

void f_store (int i, int x)
{
  int * p;
  int v[8];

  _1 = i & 7;
  p = &v[_1];
  *p = x;
  use (&v);
  v = {CLOBBER(eol)};
  return;
}


