
;; Function setup (setup, funcdef_no=2, decl_uid=3627, cgraph_uid=3, symbol_order=2)

int setup (struct src * s, int flag)
{
  struct ctx * c;
  int D.3638;

  c = mk ();
  if (flag != 0) goto <D.3635>; else goto <D.3636>;
  <D.3635>:
  c->tb = inv (s->fr);
  goto <D.3637>;
  <D.3636>:
  _1 = add1 (flag);
  c->tb.num = _1;
  <D.3637>:
  use (c);
  D.3638 = c->y;
  goto <D.3639>;
  <D.3639>:
  return D.3638;
}



;; Function inv (inv, funcdef_no=0, decl_uid=3619, cgraph_uid=1, symbol_order=0)

__attribute__((always_inline))
struct q inv (struct q a)
{
  struct q r;
  struct q D.3640;

  _1 = a.den;
  r.num = _1;
  _2 = a.num;
  r.den = _2;
  D.3640 = r;
  goto <D.3642>;
  <D.3642>:
  r = {CLOBBER(eol)};
  goto <D.3641>;
  <D.3641>:
  return D.3640;
}



;; Function add1 (add1, funcdef_no=1, decl_uid=3623, cgraph_uid=2, symbol_order=1)

int add1 (int v)
{
  int D.3643;

  D.3643 = v + 1;
  goto <D.3644>;
  <D.3644>:
  return D.3643;
}



;; Function only_always (only_always, funcdef_no=3, decl_uid=3631, cgraph_uid=4, symbol_order=3)

int only_always (struct src * s)
{
  struct ctx * c;
  int D.3645;

  c = mk ();
  c->tb = inv (s->fr);
  use (c);
  D.3645 = c->x;
  goto <D.3646>;
  <D.3646>:
  return D.3645;
}


