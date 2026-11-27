
;; Function idx (idx, funcdef_no=0, decl_uid=3610, cgraph_uid=1, symbol_order=0)

int idx (int i)
{
  const int t[6];
  int D.3626;

  t = *lC0;
  D.3626 = t[i];
  goto <D.3628>;
  <D.3628>:
  t = {CLOBBER(eol)};
  goto <D.3627>;
  <D.3627>:
  return D.3626;
}



;; Function addr (addr, funcdef_no=1, decl_uid=3614, cgraph_uid=2, symbol_order=1)

void addr ()
{
  const int u[4];

  u[0] = 1;
  u[1] = 2;
  u[2] = 3;
  u[3] = 4;
  take (&u);
  u = {CLOBBER(eol)};
  return;
}



;; Function reg (reg, funcdef_no=2, decl_uid=3618, cgraph_uid=3, symbol_order=2)

void reg ()
{
  register const struct 
  {
    int a;
    int b;
  } r;

  r.a = 5;
  r.b = 6;
  _1 = r.a;
  _2 = r.b;
  see (_1, _2);
  r = {CLOBBER(eol)};
  return;
}


