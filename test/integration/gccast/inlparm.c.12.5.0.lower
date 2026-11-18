
;; Function len (len, funcdef_no=0, decl_uid=3609, cgraph_uid=1, symbol_order=0)

int len (const struct N * l, int acc)
{
  int D.3619;

  goto <D.3612>;
  <D.3613>:
  _1 = l->v;
  acc = acc + _1;
  l = l->next;
  <D.3612>:
  if (l != 0B) goto <D.3613>; else goto <D.3611>;
  <D.3611>:
  D.3619 = acc;
  goto <D.3620>;
  <D.3620>:
  return D.3619;
}



;; Function use (use, funcdef_no=1, decl_uid=3616, cgraph_uid=2, symbol_order=1)

int use (const struct N * l, int k)
{
  int D.3621;

  D.3621 = len (l, k);
  goto <D.3622>;
  <D.3622>:
  return D.3621;
}


