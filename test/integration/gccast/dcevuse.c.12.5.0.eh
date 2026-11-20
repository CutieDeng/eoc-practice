
;; Function f_pass (f_pass, funcdef_no=0, decl_uid=3612, cgraph_uid=1, symbol_order=0)

void f_pass (struct rat q)
{
  take (q);
  return;
}



;; Function f_twice (f_twice, funcdef_no=1, decl_uid=3616, cgraph_uid=2, symbol_order=1)

int f_twice (struct rat q, int k)
{
  struct rat r;
  int D.3620;

  take (q);
  r = make (k);
  take (r);
  _1 = q.num;
  _2 = r.den;
  D.3620 = _1 + _2;
  goto <D.3622>;
  <D.3622>:
  r = {CLOBBER(eol)};
  goto <D.3621>;
  <D.3621>:
  return D.3620;
}


