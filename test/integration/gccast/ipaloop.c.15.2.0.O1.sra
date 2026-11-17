
;; Function find (find, funcdef_no=0, decl_uid=4475, cgraph_uid=1, symbol_order=0)

void * find (struct L * l, void * (*<T67e>) (struct L *, void *) f, void * d)
{
  static const char __func__[5] = "find";
  void * r;

  <bb 2> [local count: 114863530]:
  if (f_9(D) == 0B)
    goto <bb 4>; [0.00%]
  else
    goto <bb 3>; [100.00%]

  <bb 3> [local count: 114863530]:
  if (l_10(D) != 0B)
    goto <bb 5>; [94.50%]
  else
    goto <bb 7>; [5.50%]

  <bb 4> [count: 0]:
  fail (&__func__, "ipaloop.c", 17, "f");

  <bb 5> [local count: 1014686025]:
  # l_17 = PHI <l_15(6), l_10(D)(3)>
  r_14 = f_9(D) (l_17, d_12(D));
  if (r_14 != 0B)
    goto <bb 7>; [5.50%]
  else
    goto <bb 6>; [94.50%]

  <bb 6> [local count: 958878295]:
  l_15 = l_17->next;
  if (l_15 != 0B)
    goto <bb 5>; [94.50%]
  else
    goto <bb 7>; [5.50%]

  <bb 7> [local count: 114863531]:
  # r_6 = PHI <r_14(5), r_14(6), 0B(3)>
  return r_6;

}



;; Function concat (concat, funcdef_no=1, decl_uid=4485, cgraph_uid=2, symbol_order=1)

struct L * concat (struct L * head, struct L * tail)
{
  struct L * last;
  struct L * _1;
  struct L * _3;

  <bb 2> [local count: 144196801]:
  if (head_5(D) == 0B)
    goto <bb 5>; [18.09%]
  else
    goto <bb 6>; [81.91%]

  <bb 6> [local count: 118111600]:

  <bb 3> [local count: 1073741824]:
  # last_2 = PHI <head_5(D)(6), _1(7)>
  _1 = last_2->next;
  if (_1 != 0B)
    goto <bb 7>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 7> [local count: 955630224]:
  goto <bb 3>; [100.00%]

  <bb 4> [local count: 118111600]:
  last_2->next = tail_7(D);

  <bb 5> [local count: 144196801]:
  # _3 = PHI <tail_7(D)(2), head_5(D)(4)>
  return _3;

}



;; Function each (each, funcdef_no=2, decl_uid=4494, cgraph_uid=3, symbol_order=2)

void * each (struct L * l, void * (*<T67e>) (struct L *, void *) f, void * d)
{
  struct L * next;
  static const char __func__[5] = "each";
  void * r;

  <bb 2> [local count: 114863530]:
  if (f_9(D) == 0B)
    goto <bb 3>; [0.00%]
  else
    goto <bb 7>; [100.00%]

  <bb 7> [local count: 114863530]:
  goto <bb 5>; [100.00%]

  <bb 3> [count: 0]:
  fail (&__func__, "ipaloop.c", 44, "f");

  <bb 4> [local count: 1014686025]:
  next_12 = l_4->next;
  r_15 = f_9(D) (l_4, d_13(D));
  if (r_15 != 0B)
    goto <bb 6>; [5.50%]
  else
    goto <bb 8>; [94.50%]

  <bb 8> [local count: 958878294]:

  <bb 5> [local count: 1073741824]:
  # l_4 = PHI <l_10(D)(7), next_12(8)>
  # r_5 = PHI <0B(7), r_15(8)>
  if (l_4 != 0B)
    goto <bb 4>; [94.50%]
  else
    goto <bb 6>; [5.50%]

  <bb 6> [local count: 114863531]:
  # r_6 = PHI <r_15(4), r_5(5)>
  return r_6;

}



;; Function count (count, funcdef_no=3, decl_uid=4503, cgraph_uid=4, symbol_order=3)

int count (struct L * l)
{
  int n;

  <bb 2> [local count: 118111600]:
  if (l_3(D) != 0B)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 3> [local count: 955630224]:
  # l_9 = PHI <l_6(3), l_3(D)(2)>
  # n_10 = PHI <n_5(3), 0(2)>
  n_5 = n_10 + 1;
  l_6 = l_9->next;
  if (l_6 != 0B)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 4> [local count: 118111600]:
  # n_11 = PHI <n_5(3), 0(2)>
  return n_11;

}


