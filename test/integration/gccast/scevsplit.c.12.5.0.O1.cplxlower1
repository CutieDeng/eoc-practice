
;; Function show (show, funcdef_no=0, decl_uid=3611, cgraph_uid=1, symbol_order=0)

void show (int * * devs, int verbose)
{
  int r;
  unsigned char path[8];
  int j;
  int i;
  int * dev;
  int _1;
  long unsigned int _2;
  unsigned char _3;
  int _4;
  unsigned char _5;
  int _6;
  long unsigned int _8;
  long unsigned int _9;
  int * * _10;

  <bb 2> [local count: 77409107]:
  dev_41 = *devs_20(D);
  if (dev_41 != 0B)
    goto <bb 3>; [94.50%]
  else
    goto <bb 11>; [5.50%]

  <bb 3> [local count: 683819656]:
  # i_48 = PHI <i_19(10), 1(2)>
  # dev_49 = PHI <dev_21(10), dev_41(2)>
  _1 = *dev_49;
  _2 = (long unsigned int) _1;
  r_24 = get (0B, _2);
  if (r_24 < 0)
    goto <bb 4>; [5.50%]
  else
    goto <bb 5>; [94.50%]

  <bb 4> [local count: 37610081]:
  out (-2);
  path ={v} {CLOBBER(eol)};
  goto <bb 12>; [100.00%]

  <bb 5> [local count: 646209576]:
  out (r_24);
  r_27 = get (&path, 8);
  if (r_27 > 0)
    goto <bb 6>; [20.77%]
  else
    goto <bb 8>; [79.23%]

  <bb 6> [local count: 134217728]:
  _3 = path[0];
  _4 = (int) _3;
  out (_4);
  if (r_27 > 1)
    goto <bb 7>; [87.50%]
  else
    goto <bb 8>; [12.50%]

  <bb 7> [local count: 939524098]:
  # j_44 = PHI <j_30(7), 1(6)>
  _5 = path[j_44];
  _6 = (int) _5;
  out (_6);
  j_30 = j_44 + 1;
  if (r_27 > j_30)
    goto <bb 7>; [87.50%]
  else
    goto <bb 8>; [12.50%]

  <bb 8> [local count: 646209576]:
  if (verbose_31(D) != 0)
    goto <bb 9>; [33.00%]
  else
    goto <bb 10>; [67.00%]

  <bb 9> [local count: 213249159]:
  out (-1);

  <bb 10> [local count: 646209576]:
  # i_7 = PHI <i_48(9), i_48(8)>
  i_19 = i_7 + 1;
  _8 = (long unsigned int) i_7;
  _9 = _8 * 8;
  _10 = devs_20(D) + _9;
  dev_21 = *_10;
  if (dev_21 != 0B)
    goto <bb 3>; [94.50%]
  else
    goto <bb 11>; [5.50%]

  <bb 11> [local count: 39799027]:
  path ={v} {CLOBBER(eol)};

  <bb 12> [local count: 77409108]:
  return;

}


