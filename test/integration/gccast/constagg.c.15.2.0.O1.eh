
;; Function idx (idx, funcdef_no=0, decl_uid=4467, cgraph_uid=1, symbol_order=0)

int idx (int i)
{
  const int t[6];
  int D.4483;

  t = *lC0;
  D.4483 = t[i];
  goto <D.4485>;
  <D.4485>:
  t = {CLOBBER(eos)};
  goto <D.4484>;
  <D.4484>:
  return D.4483;
}



;; Function addr (addr, funcdef_no=1, decl_uid=4471, cgraph_uid=2, symbol_order=1)

void addr ()
{
  const int u[4];

  u[0] = 1;
  u[1] = 2;
  u[2] = 3;
  u[3] = 4;
  take (&u);
  u = {CLOBBER(eos)};
  return;
}



;; Function reg (reg, funcdef_no=2, decl_uid=4475, cgraph_uid=3, symbol_order=2)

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
  r = {CLOBBER(eos)};
  return;
}


