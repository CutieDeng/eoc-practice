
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
  _1 = buf[start];
  _2 = (int) _1;
  _3 = upper (_2);
  if (_3 != 0) goto <D.4482>; else goto <D.4483>;
  <D.4482>:
  _4 = buf[start];
  _5 = (unsigned char) _4;
  _6 = _5 + 32;
  _7 = (char) _6;
  buf[start] = _7;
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


