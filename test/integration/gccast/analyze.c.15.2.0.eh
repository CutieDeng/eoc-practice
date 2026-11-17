
;; Function callee (callee, funcdef_no=1, decl_uid=4472, cgraph_uid=2, symbol_order=1)

int callee (char * q)
{
  char c;
  int D.4504;

  q.0_1 = q;
  q = q.0_1 + 1;
  c = *q.0_1;
  _2 = (int) c;
  _3 = *q;
  _4 = (int) _3;
  D.4504 = _2 + _4;
  goto <D.4505>;
  <D.4505>:
  return D.4504;
}



;; Function cb (cb, funcdef_no=2, decl_uid=4476, cgraph_uid=3, symbol_order=2)

int cb (char * q)
{
  int D.4506;

  q.1_1 = q;
  q = q.1_1 + 1;
  _2 = *q.1_1;
  D.4506 = (int) _2;
  goto <D.4507>;
  <D.4507>:
  return D.4506;
}



;; Function caller (caller, funcdef_no=3, decl_uid=4479, cgraph_uid=4, symbol_order=3)

int caller (char * s)
{
  int r;
  int D.4508;

  r = callee (s);
  s.2_1 = s;
  s = s.2_1 + 1;
  _2 = *s.2_1;
  _3 = (int) _2;
  D.4508 = r + _3;
  goto <D.4509>;
  <D.4509>:
  return D.4508;
}



;; Function getcb (getcb, funcdef_no=4, decl_uid=4484, cgraph_uid=5, symbol_order=4)

int (*<T67a>) (char *) getcb ()
{
  int (*<T67a>) (char *) D.4510;

  D.4510 = cb;
  goto <D.4511>;
  <D.4511>:
  return D.4510;
}



;; Function counter (counter, funcdef_no=5, decl_uid=4487, cgraph_uid=6, symbol_order=5)

int counter ()
{
  static int n = 3;
  int D.4512;

  n.3_1 = n;
  n.4_2 = n.3_1;
  _3 = n.4_2 + 1;
  n = _3;
  D.4512 = n.4_2;
  goto <D.4513>;
  <D.4513>:
  return D.4512;
}



;; Function name (name, funcdef_no=6, decl_uid=4491, cgraph_uid=7, symbol_order=6)

const char * name ()
{
  static const char __func__[5] = "name";
  const char * D.4514;

  D.4514 = &__func__;
  goto <D.4515>;
  <D.4515>:
  return D.4514;
}



;; Function apply (apply, funcdef_no=7, decl_uid=4497, cgraph_uid=8, symbol_order=7)

int apply (int (*<T680>) (int) fp, int x)
{
  int D.4516;

  D.4516 = fp (x);
  goto <D.4517>;
  <D.4517>:
  return D.4516;
}



;; Function args (args, funcdef_no=8, decl_uid=4501, cgraph_uid=9, symbol_order=8)

int args (int a, int b)
{
  int D.4518;

  _1 = g (a);
  _2 = h (b);
  D.4518 = k (_1, _2);
  goto <D.4519>;
  <D.4519>:
  return D.4518;
}


