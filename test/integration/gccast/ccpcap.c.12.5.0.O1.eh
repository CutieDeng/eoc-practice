
;; Function code (code, funcdef_no=0, decl_uid=3611, cgraph_uid=1, symbol_order=0)

int code ()
{
  int r;
  int D.3618;

  _1 = pick ();
  if (_1 != 0) goto <D.3615>; else goto <D.3616>;
  <D.3615>:
  r = 200;
  goto <D.3617>;
  <D.3616>:
  r = -875574520;
  <D.3617>:
  _2 = (long long int) r;
  use (_2);
  note (r);
  _3 = r != 200;
  D.3618 = (int) _3;
  goto <D.3619>;
  <D.3619>:
  return D.3618;
}


