
;; Function f_nest (f_nest, funcdef_no=0, decl_uid=3610, cgraph_uid=1, symbol_order=0)

void f_nest (int n, int h, int w)
{
  int x;
  int y;
  int i;
  int _1;

  <bb 2> [local count: 1804255]:
  if (n_9(D) > 0)
    goto <bb 7>; [89.00%]
  else
    goto <bb 8>; [11.00%]

  <bb 3> [local count: 955630226]:
  # x_24 = PHI <x_15(3), 0(5)>
  _1 = i_22 + y_23;
  work (x_24, _1);
  x_15 = x_24 + 1;
  if (w_12(D) > x_15)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 4> [local count: 118111600]:
  y_13 = y_23 + 1;
  if (h_10(D) > y_13)
    goto <bb 5>; [89.00%]
  else
    goto <bb 6>; [11.00%]

  <bb 5> [local count: 118111600]:
  # y_23 = PHI <y_13(4), 0(7)>
  if (w_12(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 6> [local count: 14598063]:
  i_11 = i_22 + 1;
  if (n_9(D) > i_11)
    goto <bb 7>; [89.00%]
  else
    goto <bb 8>; [11.00%]

  <bb 7> [local count: 14598063]:
  # i_22 = PHI <i_11(6), 0(2)>
  if (h_10(D) > 0)
    goto <bb 5>; [89.00%]
  else
    goto <bb 6>; [11.00%]

  <bb 8> [local count: 1804255]:
  return;

}


