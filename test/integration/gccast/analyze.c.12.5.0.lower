
;; Function callee (callee, funcdef_no=1, decl_uid=3615, cgraph_uid=2, symbol_order=1)

int callee (char * q)
{
  char c;
  int D.3647;

  q.0_1 = q;
  q = q.0_1 + 1;
  c = *q.0_1;
  _2 = (int) c;
  _3 = *q;
  _4 = (int) _3;
  D.3647 = _2 + _4;
  goto <D.3648>;
  <D.3648>:
  return D.3647;
}



;; Function cb (cb, funcdef_no=2, decl_uid=3619, cgraph_uid=3, symbol_order=2)

int cb (char * q)
{
  int D.3649;

  q.1_1 = q;
  q = q.1_1 + 1;
  _2 = *q.1_1;
  D.3649 = (int) _2;
  goto <D.3650>;
  <D.3650>:
  return D.3649;
}



;; Function caller (caller, funcdef_no=3, decl_uid=3622, cgraph_uid=4, symbol_order=3)

int caller (char * s)
{
  int r;
  int D.3651;

  r = callee (s);
  s.2_1 = s;
  s = s.2_1 + 1;
  _2 = *s.2_1;
  _3 = (int) _2;
  D.3651 = r + _3;
  goto <D.3652>;
  <D.3652>:
  return D.3651;
}



;; Function getcb (getcb, funcdef_no=4, decl_uid=3627, cgraph_uid=5, symbol_order=4)

int (*<T5b3>) (char *) getcb ()
{
  int (*<T5b3>) (char *) D.3653;

  D.3653 = cb;
  goto <D.3654>;
  <D.3654>:
  return D.3653;
}



;; Function counter (counter, funcdef_no=5, decl_uid=3630, cgraph_uid=6, symbol_order=5)

int counter ()
{
  static int n = 3;
  int D.3655;

  n.3_1 = n;
  n.4_2 = n.3_1;
  _3 = n.4_2 + 1;
  n = _3;
  D.3655 = n.4_2;
  goto <D.3656>;
  <D.3656>:
  return D.3655;
}



;; Function name (name, funcdef_no=6, decl_uid=3634, cgraph_uid=7, symbol_order=6)

const char * name ()
{
  static const char __func__[5] = "name";
  const char * D.3657;

  D.3657 = &__func__;
  goto <D.3658>;
  <D.3658>:
  return D.3657;
}



;; Function apply (apply, funcdef_no=7, decl_uid=3640, cgraph_uid=8, symbol_order=7)

int apply (int (*<T5b9>) (int) fp, int x)
{
  int D.3659;

  D.3659 = fp (x);
  goto <D.3660>;
  <D.3660>:
  return D.3659;
}



;; Function args (args, funcdef_no=8, decl_uid=3644, cgraph_uid=9, symbol_order=8)

int args (int a, int b)
{
  int D.3661;

  _1 = g (a);
  _2 = h (b);
  D.3661 = k (_1, _2);
  goto <D.3662>;
  <D.3662>:
  return D.3661;
}


