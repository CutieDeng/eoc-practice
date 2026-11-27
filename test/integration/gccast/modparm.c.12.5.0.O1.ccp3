
;; Function show (show, funcdef_no=0, decl_uid=3608, cgraph_uid=1, symbol_order=0)

__attribute__((noinline))
void show (int * p, int n)
{
  int i;
  long unsigned int _1;
  long unsigned int _2;
  int * _3;
  int _4;

  <bb 2> [local count: 118111600]:
  if (n_8(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 3> [local count: 955630225]:
  # i_14 = PHI <i_11(3), 0(2)>
  _1 = (long unsigned int) i_14;
  _2 = _1 * 4;
  _3 = p_9(D) + _2;
  _4 = *_3;
  sink (_4);
  i_11 = i_14 + 1;
  if (n_8(D) > i_11)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 4> [local count: 118111600]:
  return;

}



;; Function run (run, funcdef_no=1, decl_uid=3617, cgraph_uid=2, symbol_order=1)

int run (int * p, int n)
{
  int k;
  int _1;

  <bb 2> [local count: 114863530]:
  if (n_6(D) > 0)
    goto <bb 4>; [94.50%]
  else
    goto <bb 5>; [5.50%]

  <bb 3> [local count: 958878296]:
  k_9 = k_17 + 1;
  n_10 = n_16 + -1;
  if (n_10 > 0)
    goto <bb 4>; [94.50%]
  else
    goto <bb 5>; [5.50%]

  <bb 4> [local count: 1014686026]:
  # n_16 = PHI <n_10(3), n_6(D)(2)>
  # k_17 = PHI <k_9(3), 0(2)>
  _1 = sink (k_17);
  if (_1 != 0)
    goto <bb 3>; [94.50%]
  else
    goto <bb 5>; [5.50%]

  <bb 5> [local count: 114863531]:
  # k_18 = PHI <k_9(3), k_17(4), 0(2)>
  show (p_11(D), k_18);
  return k_18;

}



;; Function low (low, funcdef_no=2, decl_uid=3625, cgraph_uid=3, symbol_order=2)

int low (int * p, int n)
{
  int _1;

  <bb 2> [local count: 1073741824]:
  _1 = n_2(D) & 255;
  show (p_4(D), _1);
  return n_2(D);

}


