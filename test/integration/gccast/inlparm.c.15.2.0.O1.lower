
;; Function use (use, funcdef_no=1, decl_uid=4473, cgraph_uid=2, symbol_order=1)

int use (const struct N * l, int k)
{
  int D.4476;

  D.4476 = len (l, k);
  goto <D.4477>;
  <D.4477>:
  return D.4476;
}



;; Function len (len, funcdef_no=0, decl_uid=4466, cgraph_uid=1, symbol_order=0)

int len (const struct N * l, int acc)
{
  int D.4478;

  goto <D.4469>;
  <D.4470>:
  _1 = l->v;
  acc = acc + _1;
  l = l->next;
  <D.4469>:
  if (l != 0B) goto <D.4470>; else goto <D.4468>;
  <D.4468>:
  D.4478 = acc;
  goto <D.4479>;
  <D.4479>:
  return D.4478;
}


