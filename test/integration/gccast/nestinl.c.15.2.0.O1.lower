
;; Function show (show, funcdef_no=2, decl_uid=4481, cgraph_uid=3, symbol_order=2)

void show (const struct cfg * c)
{
  keep (c);
  report (0);
  show_cfg (c);
  report (-1);
  return;
}



;; Function show_cfg (show_cfg, funcdef_no=1, decl_uid=4473, cgraph_uid=2, symbol_order=1)

void show_cfg (const struct cfg * c)
{
  int i;

  i = 0;
  goto <D.4479>;
  <D.4478>:
  show_item (c, i);
  i = i + 1;
  <D.4479>:
  _1 = c->n;
  if (i < _1) goto <D.4478>; else goto <D.4476>;
  <D.4476>:
  _2 = c->n;
  report (_2);
  return;
}



;; Function show_item (show_item, funcdef_no=0, decl_uid=4470, cgraph_uid=1, symbol_order=0)

void show_item (const struct cfg * c, int i)
{
  _1 = c->vals[0];
  _2 = i + _1;
  report (_2);
  _3 = c->vals[1];
  _4 = _3 - i;
  report (_4);
  _5 = c->vals[2];
  _6 = i * _5;
  report (_6);
  return;
}


