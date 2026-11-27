
;; Function drain (drain, funcdef_no=0, decl_uid=4468, cgraph_uid=1, symbol_order=0)

int drain ()
{
  int ret;
  _Bool _1;
  _Bool _2;
  _Bool _3;

  <bb 2> [local count: 114863530]:

  <bb 3> [local count: 1073741824]:
  ret_7 = next ();
  _1 = ret_7 == -35;
  _2 = ret_7 == -541478725;
  _3 = _1 | _2;
  if (ret_7 < 0)
    goto <bb 5>; [10.70%]
  else
    goto <bb 4>; [89.30%]

  <bb 4> [local count: 958878295]:
  show (ret_7);
  goto <bb 3>; [100.00%]

  <bb 5> [local count: 114863531]:
  return ret_7;

}



;; Function pick (pick, funcdef_no=1, decl_uid=4475, cgraph_uid=2, symbol_order=1)

void pick (int x)
{
  _Bool _1;
  _Bool _2;
  _Bool _3;

  <bb 2> [local count: 1073741824]:
  _1 = x_5(D) == 3;
  _2 = x_5(D) == -5;
  _3 = _1 | _2;
  if (x_5(D) == 3)
    goto <bb 3>; [20.74%]
  else
    goto <bb 4>; [79.26%]

  <bb 3> [local count: 222694056]:
  show (x_5(D));

  <bb 4> [local count: 1073741824]:
  return;

}



;; Function guard (guard, funcdef_no=2, decl_uid=4478, cgraph_uid=3, symbol_order=2)

void guard ()
{
  int r;
  _Bool _1;
  _Bool _2;
  _Bool _3;
  _Bool _4;
  _Bool _5;
  _Bool _6;

  <bb 2> [local count: 65830079]:

  <bb 3> [local count: 121451517]:
  r_13 = next ();
  _1 = r_13 == -35;
  _2 = r_13 == -7;
  _3 = _1 | _2;
  if (r_13 < 0)
    goto <bb 8>; [5.42%]
  else
    goto <bb 4>; [94.58%]

  <bb 4> [local count: 1073741824]:
  r_15 = next ();
  _4 = r_15 == -35;
  _5 = r_15 == -7;
  _6 = _4 | _5;
  if (_6 != 0)
    goto <bb 7>; [5.50%]
  else
    goto <bb 5>; [94.50%]

  <bb 5> [local count: 1014686025]:
  if (r_15 < 0)
    goto <bb 8>; [5.50%]
  else
    goto <bb 6>; [94.50%]

  <bb 6> [local count: 958878293]:
  show (r_15);
  goto <bb 4>; [100.00%]

  <bb 7> [local count: 59055800]:
  bad (r_15);
  if (r_15 >= 0)
    goto <bb 3>; [94.18%]
  else
    goto <bb 8>; [5.82%]

  <bb 8> [local count: 65830080]:
  return;

}


