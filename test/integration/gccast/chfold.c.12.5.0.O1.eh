
;; Function walk (walk, funcdef_no=0, decl_uid=3609, cgraph_uid=1, symbol_order=0)

int walk ()
{
  int i;
  char * * list;
  int D.3620;

  list = get_list ();
  if (list == 0B) goto <D.3618>; else goto <D.3619>;
  <D.3618>:
  D.3620 = 0;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3621>;
  <D.3619>:
  i = 0;
  goto <D.3616>;
  <D.3615>:
  _1 = (long unsigned int) i;
  _2 = _1 * 8;
  _3 = list + _2;
  _4 = *_3;
  use (_4);
  i = i + 1;
  <D.3616>:
  _5 = (long unsigned int) i;
  _6 = _5 * 8;
  _7 = list + _6;
  _8 = *_7;
  if (_8 != 0B) goto <D.3615>; else goto <D.3613>;
  <D.3613>:
  D.3620 = i;
  goto <D.3621>;
  <D.3621>:
  return D.3620;
}


