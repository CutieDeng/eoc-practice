
;; Function capture (capture, funcdef_no=0, decl_uid=4467, cgraph_uid=1, symbol_order=0)

int capture (const char * const * names, const char * * saved)
{
  const char * v;
  long unsigned int it;
  int status;
  int D.4481;
  const char * iftmp.0;

  status = 1;
  it = 0;
  goto <D.4475>;
  <D.4474>:
  _1 = it * 8;
  _2 = names + _1;
  _3 = *_2;
  v = lookup (_3);
  if (v != 0B) goto <D.4478>; else goto <D.4479>;
  <D.4478>:
  iftmp.0 = dup (v);
  goto <D.4480>;
  <D.4479>:
  iftmp.0 = 0B;
  <D.4480>:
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
  <D.4475>:
  if (it <= 1) goto <D.4474>; else goto <D.4472>;
  <D.4472>:
  D.4481 = status;
  goto <D.4482>;
  <D.4482>:
  return D.4481;
}


