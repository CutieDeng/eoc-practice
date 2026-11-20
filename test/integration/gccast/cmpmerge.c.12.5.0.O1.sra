
;; Function f_loop (f_loop, funcdef_no=0, decl_uid=3614, cgraph_uid=1, symbol_order=0)

void f_loop (char * buf)
{
  int r;
  long unsigned int n;
  _Bool _1;
  long unsigned int _2;
  int _3;
  _Bool _4;
  _Bool _6;
  _Bool _23;

  <bb 2> [local count: 10609168]:

  <bb 3> [local count: 96446980]:
  n_14 = rd (buf_12(D));
  _1 = n_14 == 0;
  _23 = n_14 != 0;

  <bb 4> [local count: 1014686025]:
  # n_25 = PHI <n_15(7), n_14(3)>
  r_17 = step (buf_12(D), n_25);
  _2 = (long unsigned int) r_17;
  n_18 = n_25 - _2;
  _3 = ready (buf_12(D));
  if (_3 != 0)
    goto <bb 5>; [33.00%]
  else
    goto <bb 6>; [67.00%]

  <bb 5> [local count: 334846387]:
  work (buf_12(D));
  goto <bb 7>; [100.00%]

  <bb 6> [local count: 679839639]:
  if (n_14 == 0)
    goto <bb 8>; [5.50%]
  else
    goto <bb 7>; [94.50%]

  <bb 7> [local count: 977294846]:
  # n_15 = PHI <n_18(6), n_18(5)>
  _4 = n_15 != 0;
  _6 = _1 | _4;
  if (_6 != 0)
    goto <bb 4>; [94.50%]
  else
    goto <bb 8>; [5.50%]

  <bb 8> [local count: 96446980]:
  if (n_14 != 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 9>; [11.00%]

  <bb 9> [local count: 10609168]:
  return;

}



;; Function f_eq_or (f_eq_or, funcdef_no=1, decl_uid=3626, cgraph_uid=2, symbol_order=1)

int f_eq_or (int x)
{
  <bb 2> [local count: 1073741824]:
  return 1;

}



;; Function f_eq_and (f_eq_and, funcdef_no=2, decl_uid=3631, cgraph_uid=3, symbol_order=2)

int f_eq_and (int x)
{
  _Bool a;
  int _1;

  <bb 2> [local count: 1073741824]:
  a_3 = x_2(D) == 3;
  _1 = (int) a_3;
  return _1;

}



;; Function f_eq_and0 (f_eq_and0, funcdef_no=3, decl_uid=3636, cgraph_uid=4, symbol_order=3)

int f_eq_and0 (int x)
{
  <bb 2> [local count: 1073741824]:
  return 0;

}



;; Function f_ne_and (f_ne_and, funcdef_no=4, decl_uid=3641, cgraph_uid=5, symbol_order=4)

int f_ne_and (int x)
{
  _Bool b;
  int _1;

  <bb 2> [local count: 1073741824]:
  b_3 = x_2(D) > 7;
  _1 = (int) b_3;
  return _1;

}



;; Function f_ne_or (f_ne_or, funcdef_no=5, decl_uid=3646, cgraph_uid=6, symbol_order=5)

int f_ne_or (int x)
{
  _Bool a;
  int _3;

  <bb 2> [local count: 1073741824]:
  a_2 = x_1(D) != 3;
  _3 = (int) a_2;
  return _3;

}



;; Function f_lt_or (f_lt_or, funcdef_no=6, decl_uid=3651, cgraph_uid=7, symbol_order=6)

int f_lt_or (int x)
{
  <bb 2> [local count: 1073741824]:
  return 1;

}



;; Function f_lt_and (f_lt_and, funcdef_no=7, decl_uid=3656, cgraph_uid=8, symbol_order=7)

int f_lt_and (int x)
{
  _Bool a;
  int _1;

  <bb 2> [local count: 1073741824]:
  a_3 = x_2(D) <= 2;
  _1 = (int) a_3;
  return _1;

}



;; Function f_gt_or (f_gt_or, funcdef_no=8, decl_uid=3661, cgraph_uid=9, symbol_order=8)

int f_gt_or (int x)
{
  _Bool a;
  int _3;

  <bb 2> [local count: 1073741824]:
  a_2 = x_1(D) > 3;
  _3 = (int) a_2;
  return _3;

}



;; Function f_disj (f_disj, funcdef_no=9, decl_uid=3666, cgraph_uid=10, symbol_order=9)

int f_disj (int x)
{
  <bb 2> [local count: 1073741824]:
  return 0;

}



;; Function f_conv (f_conv, funcdef_no=10, decl_uid=3671, cgraph_uid=11, symbol_order=10)

int f_conv (int x)
{
  <bb 2> [local count: 1073741824]:
  return 1;

}


