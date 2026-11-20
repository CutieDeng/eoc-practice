
;; Function f_loop (f_loop, funcdef_no=0, decl_uid=3614, cgraph_uid=1, symbol_order=0)

void f_loop (char * buf)
{
  int r;
  int eof;
  long unsigned int n;

  <D.3624>:
  n = rd (buf);
  _1 = n == 0;
  eof = (int) _1;
  goto <D.3622>;
  <D.3623>:
  r = step (buf, n);
  _2 = (long unsigned int) r;
  n = n - _2;
  _3 = ready (buf);
  if (_3 != 0) goto <D.3676>; else goto <D.3677>;
  <D.3676>:
  work (buf);
  goto <D.3678>;
  <D.3677>:
  if (eof != 0) goto <D.3679>; else goto <D.3680>;
  <D.3679>:
  goto <D.3621>;
  <D.3680>:
  <D.3678>:
  <D.3622>:
  if (n != 0) goto <D.3623>; else goto <D.3681>;
  <D.3681>:
  if (eof != 0) goto <D.3623>; else goto <D.3621>;
  <D.3621>:
  if (eof == 0) goto <D.3624>; else goto <D.3619>;
  <D.3619>:
  return;
}



;; Function f_eq_or (f_eq_or, funcdef_no=1, decl_uid=3626, cgraph_uid=2, symbol_order=1)

int f_eq_or (int x)
{
  _Bool b;
  _Bool a;
  int D.3682;

  a = x == 3;
  b = x != 3;
  _1 = a | b;
  D.3682 = (int) _1;
  goto <D.3683>;
  <D.3683>:
  return D.3682;
}



;; Function f_eq_and (f_eq_and, funcdef_no=2, decl_uid=3631, cgraph_uid=3, symbol_order=2)

int f_eq_and (int x)
{
  _Bool b;
  _Bool a;
  int D.3684;

  a = x == 3;
  b = x <= 4;
  _1 = (int) a;
  _2 = (int) b;
  D.3684 = _1 & _2;
  goto <D.3685>;
  <D.3685>:
  return D.3684;
}



;; Function f_eq_and0 (f_eq_and0, funcdef_no=3, decl_uid=3636, cgraph_uid=4, symbol_order=3)

int f_eq_and0 (int x)
{
  _Bool b;
  _Bool a;
  int D.3686;

  a = x == 3;
  b = x > 5;
  _1 = (int) a;
  _2 = (int) b;
  D.3686 = _1 & _2;
  goto <D.3687>;
  <D.3687>:
  return D.3686;
}



;; Function f_ne_and (f_ne_and, funcdef_no=4, decl_uid=3641, cgraph_uid=5, symbol_order=4)

int f_ne_and (int x)
{
  _Bool b;
  _Bool a;
  int D.3688;

  a = x != 3;
  b = x > 7;
  _1 = (int) a;
  _2 = (int) b;
  D.3688 = _1 & _2;
  goto <D.3689>;
  <D.3689>:
  return D.3688;
}



;; Function f_ne_or (f_ne_or, funcdef_no=5, decl_uid=3646, cgraph_uid=6, symbol_order=5)

int f_ne_or (int x)
{
  _Bool b;
  _Bool a;
  int D.3690;

  a = x != 3;
  b = x == 9;
  _1 = a | b;
  D.3690 = (int) _1;
  goto <D.3691>;
  <D.3691>:
  return D.3690;
}



;; Function f_lt_or (f_lt_or, funcdef_no=6, decl_uid=3651, cgraph_uid=7, symbol_order=6)

int f_lt_or (int x)
{
  _Bool b;
  _Bool a;
  int D.3692;

  a = x <= 2;
  b = x > 1;
  _1 = a | b;
  D.3692 = (int) _1;
  goto <D.3693>;
  <D.3693>:
  return D.3692;
}



;; Function f_lt_and (f_lt_and, funcdef_no=7, decl_uid=3656, cgraph_uid=8, symbol_order=7)

int f_lt_and (int x)
{
  _Bool b;
  _Bool a;
  int D.3694;

  a = x <= 2;
  b = x <= 6;
  _1 = (int) a;
  _2 = (int) b;
  D.3694 = _1 & _2;
  goto <D.3695>;
  <D.3695>:
  return D.3694;
}



;; Function f_gt_or (f_gt_or, funcdef_no=8, decl_uid=3661, cgraph_uid=9, symbol_order=8)

int f_gt_or (int x)
{
  _Bool b;
  _Bool a;
  int D.3696;

  a = x > 3;
  b = x > 7;
  _1 = a | b;
  D.3696 = (int) _1;
  goto <D.3697>;
  <D.3697>:
  return D.3696;
}



;; Function f_disj (f_disj, funcdef_no=9, decl_uid=3666, cgraph_uid=10, symbol_order=9)

int f_disj (int x)
{
  _Bool b;
  _Bool a;
  int D.3698;

  a = x <= 1;
  b = x > 6;
  _1 = (int) a;
  _2 = (int) b;
  D.3698 = _1 & _2;
  goto <D.3699>;
  <D.3699>:
  return D.3698;
}



;; Function f_conv (f_conv, funcdef_no=10, decl_uid=3671, cgraph_uid=11, symbol_order=10)

int f_conv (int x)
{
  _Bool b;
  _Bool a;
  int D.3700;

  a = x == 0;
  b = x != 0;
  _1 = a | b;
  D.3700 = (int) _1;
  goto <D.3701>;
  <D.3701>:
  return D.3700;
}


