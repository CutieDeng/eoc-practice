
;; Function cold_loop (cold_loop, funcdef_no=0, decl_uid=3609, cgraph_uid=1, symbol_order=0) (unlikely executed)

__attribute__((cold))
int cold_loop (int n)
{
  int i;
  int s;
  int _7;

  <bb 2> [local count: 118111600]:
  goto <bb 4>; [100.00%]

  <bb 3> [local count: 955630225]:
  _7 = get (i_2);
  s_8 = s_1 + _7;
  i_9 = i_2 + 1;

  <bb 4> [local count: 1073741824]:
  # s_1 = PHI <0(2), s_8(3)>
  # i_2 = PHI <0(2), i_9(3)>
  if (i_2 < n_5(D))
    goto <bb 3>; [89.00%]
  else
    goto <bb 5>; [11.00%]

  <bb 5> [local count: 118111600]:
  return s_1;

}



;; Function cold_const (cold_const, funcdef_no=1, decl_uid=3618, cgraph_uid=2, symbol_order=1) (unlikely executed)

__attribute__((cold))
int cold_const ()
{
  int i;
  int s;
  int _6;

  <bb 2> [local count: 97603128]:

  <bb 3> [local count: 976138697]:
  # s_12 = PHI <s_7(3), 0(2)>
  # i_14 = PHI <i_8(3), 0(2)>
  _6 = get (i_14);
  s_7 = s_12 + _6;
  i_8 = i_14 + 1;
  if (i_8 <= 9)
    goto <bb 3>; [90.91%]
  else
    goto <bb 4>; [9.09%]

  <bb 4> [local count: 97603128]:
  # s_13 = PHI <s_7(3)>
  return s_13;

}



;; Function cold_guard (cold_guard, funcdef_no=2, decl_uid=3627, cgraph_uid=3, symbol_order=2) (unlikely executed)

__attribute__((cold))
void cold_guard (int n)
{
  int i;
  int _1;

  <bb 2> [local count: 160390549]:
  if (n_5(D) <= 0)
    goto <bb 5>; [26.36%]
  else
    goto <bb 3>; [73.64%]

  <bb 3> [local count: 118111600]:
  if (n_5(D) > 0)
    goto <bb 4>; [89.00%]
  else
    goto <bb 5>; [11.00%]

  <bb 4> [local count: 955630226]:
  # i_12 = PHI <i_9(4), 0(3)>
  _1 = get (i_12);
  put (_1);
  i_9 = i_12 + 1;
  if (n_5(D) > i_9)
    goto <bb 4>; [89.00%]
  else
    goto <bb 5>; [11.00%]

  <bb 5> [local count: 160390549]:
  return;

}



;; Function cold_inv (cold_inv, funcdef_no=3, decl_uid=3636, cgraph_uid=4, symbol_order=3) (unlikely executed)

__attribute__((cold))
void cold_inv (int n, int m)
{
  int i;
  _Bool _1;
  _Bool _2;
  _Bool _3;

  <bb 2> [local count: 118111600]:
  goto <bb 4>; [100.00%]

  <bb 3> [local count: 955630225]:
  put (i_4);
  i_10 = i_4 + 1;

  <bb 4> [local count: 1073741824]:
  # i_4 = PHI <0(2), i_10(3)>
  _1 = i_4 < n_7(D);
  _2 = m_8(D) > 3;
  _3 = _1 & _2;
  if (_3 != 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 5>; [11.00%]

  <bb 5> [local count: 118111600]:
  return;

}



;; Function hot_loop (hot_loop, funcdef_no=4, decl_uid=3644, cgraph_uid=5, symbol_order=4)

int hot_loop (int n)
{
  int i;
  int s;
  int _7;

  <bb 2> [local count: 118111600]:
  if (n_5(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 3> [local count: 955630225]:
  # s_13 = PHI <s_8(3), 0(2)>
  # i_15 = PHI <i_9(3), 0(2)>
  _7 = get (i_15);
  s_8 = s_13 + _7;
  i_9 = i_15 + 1;
  if (n_5(D) > i_9)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 4> [local count: 118111600]:
  # s_14 = PHI <s_8(3), 0(2)>
  return s_14;

}


