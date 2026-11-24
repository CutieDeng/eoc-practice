
;; Function show (show, funcdef_no=2, decl_uid=4480, cgraph_uid=3, symbol_order=2)

void show (const struct cfg * c)
{
  int i;
  int _9;
  int verbose.0_10;
  int _11;
  int _12;
  int _18;
  int _20;

  <bb 2> [local count: 1073741824]:
  report (0);
  _18 = c_3(D)->n;
  if (_18 > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 6>; [11.00%]

  <bb 3> [local count: 8687547538]:
  # i_19 = PHI <i_8(5), 0(2)>
  verbose.0_10 = verbose;
  if (verbose.0_10 != 0)
    goto <bb 4>; [33.00%]
  else
    goto <bb 5>; [67.00%]

  <bb 4> [local count: 2866890672]:
  report (i_19);

  <bb 5> [local count: 8687547538]:
  _11 = MEM <const struct cfg> [(const int *)c_3(D)].vals[i_19];
  _12 = i_19 + _11;
  report (_12);
  i_8 = i_19 + 1;
  _9 = c_3(D)->n;
  if (i_8 < _9)
    goto <bb 3>; [89.00%]
  else
    goto <bb 6>; [11.00%]

  <bb 6> [local count: 1073741824]:
  # _20 = PHI <_9(5), _18(2)>
  report (_20);
  report (-1);
  return;

}


