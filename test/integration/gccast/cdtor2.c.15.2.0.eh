
;; Function second (second, funcdef_no=0, decl_uid=4466, cgraph_uid=3, symbol_order=2)

__attribute__((constructor))
void second ()
{
  a.0_1 = a;
  _2 = a.0_1 + 2;
  b = _2;
  return;
}



;; Function first (first, funcdef_no=1, decl_uid=4464, cgraph_uid=4, symbol_order=3)

__attribute__((constructor))
void first ()
{
  a = 1;
  return;
}



;; Function sum (sum, funcdef_no=2, decl_uid=4474, cgraph_uid=5, symbol_order=4)

int sum ()
{
  int D.4477;

  a.1_1 = a;
  b.2_2 = b;
  D.4477 = a.1_1 + b.2_2;
  goto <D.4478>;
  <D.4478>:
  return D.4477;
}



;; Function _sub_I_65535_0 (_sub_I_65535_0, funcdef_no=3, decl_uid=4482, cgraph_uid=6, symbol_order=5)

void _sub_I_65535_0 ()
{
  first ();
  second ();
  return;
}


