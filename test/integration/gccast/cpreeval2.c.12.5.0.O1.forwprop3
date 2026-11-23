
;; Function set_two (set_two, funcdef_no=0, decl_uid=3614, cgraph_uid=1, symbol_order=0)

void set_two (struct two * t, struct pair * p)
{
  int SR.1;
  int SR.0;

  <bb 2> [local count: 1073741824]:
  SR.0_6 = MEM <int> [(struct pair *)p_2(D)];
  SR.1_7 = MEM <int> [(struct pair *)p_2(D) + 4B];
  MEM <int> [(struct two *)t_3(D)] = SR.0_6;
  MEM <int> [(struct two *)t_3(D) + 4B] = SR.1_7;
  t_3(D)->y.a = 1;
  t_3(D)->y.b = 2;
  return;

}



;; Function swap_two (swap_two, funcdef_no=1, decl_uid=3618, cgraph_uid=2, symbol_order=1)

void swap_two (struct two * q)
{
  int SR.6;
  int SR.5;
  int SR.4;
  int SR.3;
  struct two t;

  <bb 2> [local count: 1073741824]:
  t = *q_2(D);
  SR.3_6 = MEM <int> [(struct pair *)&t + 8B];
  SR.4_7 = MEM <int> [(struct pair *)&t + 12B];
  SR.5_8 = MEM <int> [(struct pair *)&t];
  SR.6_9 = MEM <int> [(struct pair *)&t + 4B];
  MEM <int> [(struct pair *)&t] = SR.3_6;
  MEM <int> [(struct pair *)&t + 4B] = SR.4_7;
  MEM <int> [(struct pair *)&t + 8B] = SR.5_8;
  MEM <int> [(struct pair *)&t + 12B] = SR.6_9;
  use_two (&t);
  t ={v} {CLOBBER(eol)};
  return;

}


