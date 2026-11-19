
;; Function vrphi (vrphi, funcdef_no=0, decl_uid=4468, cgraph_uid=1, symbol_order=0)

int vrphi (int a)
{
  int ret;
  int _1;
  int _2;
  _Bool _3;
  _Bool _4;
  _Bool _5;
  int _7;

  <bb 2> [local count: 1073741824]:
  ret_13 = op (a_11(D));
  if (ret_13 < 0)
    goto <bb 5>; [42.09%]
  else
    goto <bb 3>; [57.91%]

  <bb 3> [local count: 621803888]:
  _1 = a_11(D) + 1;
  ret_15 = op (_1);
  if (ret_15 < 0)
    goto <bb 5>; [42.09%]
  else
    goto <bb 4>; [57.91%]

  <bb 4> [local count: 360086630]:
  _2 = a_11(D) + 2;
  ret_17 = op (_2);
  if (ret_17 < 0)
    goto <bb 5>; [26.36%]
  else
    goto <bb 7>; [73.64%]

  <bb 5> [local count: 808574029]:
  # ret_6 = PHI <ret_13(2), ret_15(3), ret_17(4)>
end:
  fin ();
  _3 = ret_6 < 0;
  _4 = ret_6 != -541478725;
  _5 = _3 & _4;
  if (_5 != 0)
    goto <bb 6>; [33.00%]
  else
    goto <bb 7>; [67.00%]

  <bb 6> [local count: 266829428]:
  report (ret_6);

  <bb 7> [local count: 1073741824]:
  # _7 = PHI <0(4), 1(6), 1(5)>
  return _7;

}


