
;; Function f (f, funcdef_no=0, decl_uid=4474, cgraph_uid=1, symbol_order=0)

void f ()
{
  struct R D.4478 = {.num=25, .den=1};
  struct R D.4477 = {.num=1, .den=25};
  struct C * c;

  c = mk ();
  c->tb.num = 1;
  c->tb.den = 25;
  c->fr.num = 25;
  c->fr.den = 1;
  use (c);
  D.4477 = {CLOBBER(eos)};
  D.4478 = {CLOBBER(eos)};
  return;
}


