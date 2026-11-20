
;; Function f_loop (f_loop, funcdef_no=0, decl_uid=4471, cgraph_uid=1, symbol_order=0)

void f_loop (char * buf)
{
  int r;
  int eof;
  long unsigned int n;

  <D.4481>:
  n = rd (buf);
  _1 = n == 0;
  eof = (int) _1;
  goto <D.4479>;
  <D.4480>:
  r = step (buf, n);
  _2 = (long unsigned int) r;
  n = n - _2;
  _3 = ready (buf);
  if (_3 != 0) goto <D.4533>; else goto <D.4534>;
  <D.4533>:
  work (buf);
  goto <D.4535>;
  <D.4534>:
  if (eof != 0) goto <D.4536>; else goto <D.4537>;
  <D.4536>:
  goto <D.4478>;
  <D.4537>:
  <D.4535>:
  <D.4479>:
  if (n != 0) goto <D.4480>; else goto <D.4538>;
  <D.4538>:
  if (eof != 0) goto <D.4480>; else goto <D.4478>;
  <D.4478>:
  if (eof == 0) goto <D.4481>; else goto <D.4476>;
  <D.4476>:
  return;
}



;; Function f_eq_or (f_eq_or, funcdef_no=1, decl_uid=4483, cgraph_uid=2, symbol_order=1)

int f_eq_or (int x)
{
  _Bool b;
  _Bool a;
  int D.4539;

  a = x == 3;
  b = x != 3;
  _1 = a | b;
  D.4539 = (int) _1;
  goto <D.4540>;
  <D.4540>:
  return D.4539;
}



;; Function f_eq_and (f_eq_and, funcdef_no=2, decl_uid=4488, cgraph_uid=3, symbol_order=2)

int f_eq_and (int x)
{
  _Bool b;
  _Bool a;
  int D.4541;

  a = x == 3;
  b = x <= 4;
  _1 = (int) a;
  _2 = (int) b;
  D.4541 = _1 & _2;
  goto <D.4542>;
  <D.4542>:
  return D.4541;
}



;; Function f_eq_and0 (f_eq_and0, funcdef_no=3, decl_uid=4493, cgraph_uid=4, symbol_order=3)

int f_eq_and0 (int x)
{
  _Bool b;
  _Bool a;
  int D.4543;

  a = x == 3;
  b = x > 5;
  _1 = (int) a;
  _2 = (int) b;
  D.4543 = _1 & _2;
  goto <D.4544>;
  <D.4544>:
  return D.4543;
}



;; Function f_ne_and (f_ne_and, funcdef_no=4, decl_uid=4498, cgraph_uid=5, symbol_order=4)

int f_ne_and (int x)
{
  _Bool b;
  _Bool a;
  int D.4545;

  a = x != 3;
  b = x > 7;
  _1 = (int) a;
  _2 = (int) b;
  D.4545 = _1 & _2;
  goto <D.4546>;
  <D.4546>:
  return D.4545;
}



;; Function f_ne_or (f_ne_or, funcdef_no=5, decl_uid=4503, cgraph_uid=6, symbol_order=5)

int f_ne_or (int x)
{
  _Bool b;
  _Bool a;
  int D.4547;

  a = x != 3;
  b = x == 9;
  _1 = a | b;
  D.4547 = (int) _1;
  goto <D.4548>;
  <D.4548>:
  return D.4547;
}



;; Function f_lt_or (f_lt_or, funcdef_no=6, decl_uid=4508, cgraph_uid=7, symbol_order=6)

int f_lt_or (int x)
{
  _Bool b;
  _Bool a;
  int D.4549;

  a = x <= 2;
  b = x > 1;
  _1 = a | b;
  D.4549 = (int) _1;
  goto <D.4550>;
  <D.4550>:
  return D.4549;
}



;; Function f_lt_and (f_lt_and, funcdef_no=7, decl_uid=4513, cgraph_uid=8, symbol_order=7)

int f_lt_and (int x)
{
  _Bool b;
  _Bool a;
  int D.4551;

  a = x <= 2;
  b = x <= 6;
  _1 = (int) a;
  _2 = (int) b;
  D.4551 = _1 & _2;
  goto <D.4552>;
  <D.4552>:
  return D.4551;
}



;; Function f_gt_or (f_gt_or, funcdef_no=8, decl_uid=4518, cgraph_uid=9, symbol_order=8)

int f_gt_or (int x)
{
  _Bool b;
  _Bool a;
  int D.4553;

  a = x > 3;
  b = x > 7;
  _1 = a | b;
  D.4553 = (int) _1;
  goto <D.4554>;
  <D.4554>:
  return D.4553;
}



;; Function f_disj (f_disj, funcdef_no=9, decl_uid=4523, cgraph_uid=10, symbol_order=9)

int f_disj (int x)
{
  _Bool b;
  _Bool a;
  int D.4555;

  a = x <= 1;
  b = x > 6;
  _1 = (int) a;
  _2 = (int) b;
  D.4555 = _1 & _2;
  goto <D.4556>;
  <D.4556>:
  return D.4555;
}



;; Function f_conv (f_conv, funcdef_no=10, decl_uid=4528, cgraph_uid=11, symbol_order=10)

int f_conv (int x)
{
  _Bool b;
  _Bool a;
  int D.4557;

  a = x == 0;
  b = x != 0;
  _1 = a | b;
  D.4557 = (int) _1;
  goto <D.4558>;
  <D.4558>:
  return D.4557;
}


