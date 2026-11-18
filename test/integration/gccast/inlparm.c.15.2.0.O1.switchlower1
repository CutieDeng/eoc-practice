
;; Function use (use, funcdef_no=1, decl_uid=4473, cgraph_uid=2, symbol_order=1)

int use (const struct N * l, int k)
{
  int acc;
  const struct N * l;
  int _6;

  <bb 2> [local count: 1073741824]:
  if (l_2(D) != 0B)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 3> [local count: 8687547538]:
  # l_11 = PHI <l_9(3), l_2(D)(2)>
  # acc_12 = PHI <acc_8(3), k_3(D)(2)>
  _6 = l_11->v;
  acc_8 = _6 + acc_12;
  l_9 = l_11->next;
  if (l_9 != 0B)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 4> [local count: 1073741824]:
  # acc_13 = PHI <acc_8(3), k_3(D)(2)>
  return acc_13;

}


