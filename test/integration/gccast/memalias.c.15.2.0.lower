
;; Function show_item (show_item, funcdef_no=0, decl_uid=4469, cgraph_uid=1, symbol_order=0)

void show_item (const int * p, int i)
{
  verbose.0_1 = verbose;
  if (verbose.0_1 != 0) goto <D.4483>; else goto <D.4484>;
  <D.4483>:
  report (i);
  <D.4484>:
  _2 = *p;
  _3 = i + _2;
  report (_3);
  return;
}



;; Function show_cfg (show_cfg, funcdef_no=1, decl_uid=4472, cgraph_uid=2, symbol_order=1)

void show_cfg (const struct cfg * c)
{
  int i;

  i = 0;
  goto <D.4478>;
  <D.4477>:
  _1 = &c->vals[i];
  show_item (_1, i);
  i = i + 1;
  <D.4478>:
  _2 = c->n;
  if (i < _2) goto <D.4477>; else goto <D.4475>;
  <D.4475>:
  _3 = c->n;
  report (_3);
  return;
}



;; Function show (show, funcdef_no=2, decl_uid=4480, cgraph_uid=3, symbol_order=2)

void show (const struct cfg * c)
{
  report (0);
  show_cfg (c);
  report (-1);
  return;
}


