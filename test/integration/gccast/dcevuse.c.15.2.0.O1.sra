
;; Function f_pass (f_pass, funcdef_no=0, decl_uid=4469, cgraph_uid=1, symbol_order=0)

void f_pass (struct rat q)
{
  <bb 2> [local count: 1073741824]:
  take (q);
  return;

}



;; Function f_twice (f_twice, funcdef_no=1, decl_uid=4473, cgraph_uid=2, symbol_order=1)

int f_twice (struct rat q, int k)
{
  struct rat r;
  int _1;
  int _2;
  int _8;

  <bb 2> [local count: 1073741824]:
  take (q);
  r = make (k_5(D));
  take (r);
  _1 = q.num;
  _2 = r.den;
  _8 = _1 + _2;
  r ={v} {CLOBBER(eos)};
  return _8;

}


