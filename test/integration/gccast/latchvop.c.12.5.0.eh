
;; Function serve (serve, funcdef_no=0, decl_uid=3611, cgraph_uid=1, symbol_order=0)

void serve (int * s)
{
  <D.3618>:
  <D.3617>:
  _1 = poll1 ();
  *s = _1;
  _2 = check (s);
  if (_2 == 0) goto <D.3620>; else goto <D.3621>;
  <D.3620>:
  // predicted unlikely by continue predictor.
  goto <D.3616>;
  <D.3621>:
  _3 = s + 4;
  _4 = *_3;
  _5 = _4 & 4;
  if (_5 == 0) goto <D.3622>; else goto <D.3623>;
  <D.3622>:
  // predicted unlikely by continue predictor.
  goto <D.3616>;
  <D.3623>:
  goto <D.3615>;
  <D.3616>:
  goto <D.3617>;
  <D.3615>:
  _6 = act ();
  if (_6 != 0) goto <D.3624>; else goto <D.3625>;
  <D.3624>:
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3626>;
  <D.3625>:
  goto <D.3618>;
  <D.3626>:
  return;
}


