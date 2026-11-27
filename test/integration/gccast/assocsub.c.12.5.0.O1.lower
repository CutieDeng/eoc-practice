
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
  buf.0_1 = buf;
  _2 = (sizetype) start;
  _3 = buf.0_1 + _2;
  _4 = *_3;
  _5 = (int) _4;
  _6 = upper (_5);
  if (_6 != 0) goto <D.3625>; else goto <D.3626>;
  <D.3625>:
  buf.1_7 = buf;
  _8 = (sizetype) start;
  _9 = buf.1_7 + _8;
  _10 = *_9;
  _11 = (unsigned char) _10;
  _12 = _11 + 32;
  buf.2_13 = buf;
  _14 = (sizetype) start;
  _15 = buf.2_13 + _14;
  _16 = (char) _12;
  *_15 = _16;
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


