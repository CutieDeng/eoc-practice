
;; Function flip (flip, funcdef_no=0, decl_uid=4469, cgraph_uid=1, symbol_order=0)

int flip (int start, int end)
{
  int t;
  int D.4479;

  if (start == end) goto <D.4477>; else goto <D.4478>;
  <D.4477>:
  D.4479 = 0;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4484>;
  <D.4478>:
  if (start > end) goto <D.4480>; else goto <D.4481>;
  <D.4480>:
  t = start;
  start = end;
  end = t;
  <D.4481>:
  mark (start, end);
  goto <D.4475>;
  <D.4474>:
  buf.0_1 = buf;
  _2 = (sizetype) start;
  _3 = buf.0_1 + _2;
  _4 = *_3;
  _5 = (int) _4;
  _6 = upper (_5);
  if (_6 != 0) goto <D.4482>; else goto <D.4483>;
  <D.4482>:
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
  <D.4483>:
  start = start + 1;
  <D.4475>:
  if (start != end) goto <D.4474>; else goto <D.4472>;
  <D.4472>:
  D.4479 = 0;
  goto <D.4484>;
  <D.4484>:
  return D.4479;
}


