
;; Function half (half, funcdef_no=0, decl_uid=4465, cgraph_uid=1, symbol_order=0)

struct S * half (struct S * slist)
{
  struct S * right;
  struct S * _3;

  <bb 2> [local count: 169369909]:
  if (slist_4(D) == 0B)
    goto <bb 7>; [18.09%]
  else
    goto <bb 3>; [81.91%]

  <bb 3> [local count: 138730893]:
  right_6 = slist_4(D)->next;
  if (right_6 == 0B)
    goto <bb 7>; [18.09%]
  else
    goto <bb 6>; [81.91%]

  <bb 4> [local count: 996582262]:
  right_8 = right_7->next;
  if (right_8 == 0B)
    goto <bb 7>; [3.66%]
  else
    goto <bb 5>; [96.34%]

  <bb 5> [local count: 960107350]:
  slist_9 = slist_12->next;
  if (right_8 != 0B)
    goto <bb 6>; [95.91%]
  else
    goto <bb 7>; [4.09%]

  <bb 6> [local count: 1034442872]:
  # slist_12 = PHI <slist_9(5), slist_4(D)(3)>
  # right_13 = PHI <right_8(5), right_6(3)>
  right_7 = right_13->next;
  if (right_7 != 0B)
    goto <bb 4>; [96.34%]
  else
    goto <bb 7>; [3.66%]

  <bb 7> [local count: 169369909]:
  # _3 = PHI <slist_4(D)(2), slist_4(D)(3), slist_12(4), slist_9(5), slist_12(6)>
  return _3;

}


