
;; Function flip (flip, funcdef_no=0, decl_uid=3612, cgraph_uid=1, symbol_order=0)

int flip (int start, int end)
{
  int t;
  int D.3622;

  if (start == end) goto <D.3620>; else goto <D.3621>;
  <D.3620>:
  D.3622 = 0;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.3627>;
  <D.3621>:
  if (start > end) goto <D.3623>; else goto <D.3624>;
  <D.3623>:
  t = start;
  start = end;
  end = t;
  <D.3624>:
  mark (start, end);
  goto <D.3618>;
  <D.3617>:
  _1 = buf[start];
  _2 = (int) _1;
  _3 = upper (_2);
  if (_3 != 0) goto <D.3625>; else goto <D.3626>;
  <D.3625>:
  _4 = buf[start];
  _5 = (unsigned char) _4;
  _6 = _5 + 32;
  _7 = (char) _6;
  buf[start] = _7;
  <D.3626>:
  start = start + 1;
  <D.3618>:
  if (start != end) goto <D.3617>; else goto <D.3615>;
  <D.3615>:
  D.3622 = 0;
  goto <D.3627>;
  <D.3627>:
  return D.3622;
}


