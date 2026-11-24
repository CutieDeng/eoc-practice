
;; Function flip (flip, funcdef_no=0, decl_uid=4467, cgraph_uid=1, symbol_order=0)

struct pt flip (struct pt q)
{
  struct pt D.4492;
  int _1;
  int _2;

  <bb 2> [local count: 1073741824]:
  _1 = q.y;
  _2 = q.x;
  D.4492.x = _1;
  D.4492.y = _2;
  return D.4492;

}



;; Function sum_param (sum_param, funcdef_no=1, decl_uid=4471, cgraph_uid=2, symbol_order=1)

int sum_param (struct pt p)
{
  int p$y;
  int p$x;
  int _1;
  int _2;
  int _4;

  <bb 2> [local count: 1073741824]:
  p$x_5 = p.x;
  p$y_6 = p.y;
  _1 = p$x_5 * p$x_5;
  _2 = p$y_6 * p$y_6;
  _4 = _1 + _2;
  return _4;

}



;; Function zero_init (zero_init, funcdef_no=2, decl_uid=4474, cgraph_uid=3, symbol_order=2)

int zero_init (int a)
{
  <bb 2> [local count: 1073741824]:
  sink (0);
  return a_2(D);

}



;; Function copy_pair (copy_pair, funcdef_no=3, decl_uid=4479, cgraph_uid=4, symbol_order=3)

int copy_pair (int a, int b)
{
  <bb 2> [local count: 1073741824]:
  sink (a_2(D));
  sink (b_3(D));
  return a_2(D);

}



;; Function set_two (set_two, funcdef_no=4, decl_uid=4488, cgraph_uid=5, symbol_order=4)

void set_two (struct two * t, struct pt * p)
{
  int SR.15;
  int SR.14;

  <bb 2> [local count: 1073741824]:
  SR.14_6 = MEM <int> [(struct pt *)p_2(D)];
  SR.15_7 = MEM <int> [(struct pt *)p_2(D) + 4B];
  MEM <int> [(struct two *)t_3(D)] = SR.14_6;
  MEM <int> [(struct two *)t_3(D) + 4B] = SR.15_7;
  t_3(D)->b.x = 1;
  t_3(D)->b.y = 2;
  return;

}


