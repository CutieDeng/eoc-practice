
;; Function f_pass (f_pass, funcdef_no=0, decl_uid=4469, cgraph_uid=1, symbol_order=0)

void f_pass (struct rat q)
{
  take (q);
  return;
}



;; Function f_twice (f_twice, funcdef_no=1, decl_uid=4473, cgraph_uid=2, symbol_order=1)

int f_twice (struct rat q, int k)
{
  struct rat r;
  int D.4477;

  take (q);
  r = make (k);
  take (r);
  _1 = q.num;
  _2 = r.den;
  D.4477 = _1 + _2;
  goto <D.4479>;
  <D.4479>:
  r = {CLOBBER(eos)};
  goto <D.4478>;
  <D.4478>:
  return D.4477;
}


