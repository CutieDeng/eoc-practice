
;; Function capture (capture, funcdef_no=0, decl_uid=3610, cgraph_uid=1, symbol_order=0)

int capture (const char * const * names, const char * * saved)
{
  const char * v;
  long unsigned int it;
  int status;
  int D.3624;
  const char * iftmp.0;

  status = 1;
  it = 0;
  goto <D.3618>;
  <D.3617>:
  _1 = it * 8;
  _2 = names + _1;
  _3 = *_2;
  v = lookup (_3);
  if (v != 0B) goto <D.3621>; else goto <D.3622>;
  <D.3621>:
  iftmp.0 = dup (v);
  goto <D.3623>;
  <D.3622>:
  iftmp.0 = 0B;
  <D.3623>:
  _4 = it * 8;
  _5 = saved + _4;
  *_5 = iftmp.0;
  _6 = it * 8;
  _7 = saved + _6;
  _8 = *_7;
  _9 = _8 != 0B;
  _10 = (int) _9;
  status = status & _10;
  it = it + 1;
  <D.3618>:
  if (it <= 1) goto <D.3617>; else goto <D.3615>;
  <D.3615>:
  D.3624 = status;
  goto <D.3625>;
  <D.3625>:
  return D.3624;
}


