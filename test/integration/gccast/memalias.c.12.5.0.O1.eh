
;; Function show (show, funcdef_no=2, decl_uid=3623, cgraph_uid=3, symbol_order=2)

void show (const struct cfg * c)
{
  report (0);
  show_cfg (c);
  report (-1);
  return;
}



;; Function show_cfg (show_cfg, funcdef_no=1, decl_uid=3615, cgraph_uid=2, symbol_order=1)

void show_cfg (const struct cfg * c)
{
  int i;

  i = 0;
  goto <D.3621>;
  <D.3620>:
  _1 = &c->vals[i];
  show_item (_1, i);
  i = i + 1;
  <D.3621>:
  _2 = c->n;
  if (i < _2) goto <D.3620>; else goto <D.3618>;
  <D.3618>:
  _3 = c->n;
  report (_3);
  return;
}



;; Function show_item (show_item, funcdef_no=0, decl_uid=3612, cgraph_uid=1, symbol_order=0)

void show_item (const int * p, int i)
{
  verbose.0_1 = verbose;
  if (verbose.0_1 != 0) goto <D.3626>; else goto <D.3627>;
  <D.3626>:
  report (i);
  <D.3627>:
  _2 = *p;
  _3 = i + _2;
  report (_3);
  return;
}


