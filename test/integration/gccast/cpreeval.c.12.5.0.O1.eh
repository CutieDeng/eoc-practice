
;; Function set_tb (set_tb, funcdef_no=0, decl_uid=3619, cgraph_uid=1, symbol_order=0)

void set_tb (struct ctx * c, int k)
{
  struct pair D.3621 = {.a=1, .b=_1};

  _1 = c->rate;
  c->tb.a = 1;
  c->tb.b = _1;
  D.3621 = {CLOBBER(eol)};
  if (k != 0) goto <D.3637>; else goto <D.3638>;
  <D.3637>:
  _2 = c->flags;
  _3 = _2 | 4;
  c->flags = _3;
  <D.3638>:
  return;
}



;; Function set_q (set_q, funcdef_no=1, decl_uid=3624, cgraph_uid=2, symbol_order=1)

void set_q (struct ctx * c, int v)
{
  struct quad D.3626 = {};

  c->q = {};
  c->q.b = v;
  D.3626 = {CLOBBER(eol)};
  return;
}



;; Function pick_rate (pick_rate, funcdef_no=2, decl_uid=3629, cgraph_uid=3, symbol_order=2)

void pick_rate (struct ctx * c, const int * const * rates)
{
  int i;

  _1 = *rates;
  if (_1 != 0B) goto <D.3639>; else goto <D.3640>;
  <D.3639>:
  _2 = *rates;
  _3 = *_2;
  c->rate = _3;
  i = 0;
  goto <D.3635>;
  <D.3634>:
  _4 = *rates;
  _5 = (long unsigned int) i;
  _6 = _5 * 4;
  _7 = _4 + _6;
  _8 = *_7;
  if (_8 == 44100) goto <D.3641>; else goto <D.3642>;
  <D.3641>:
  c->rate = 44100;
  <D.3642>:
  i = i + 1;
  <D.3635>:
  _9 = *rates;
  _10 = (long unsigned int) i;
  _11 = _10 * 4;
  _12 = _9 + _11;
  _13 = *_12;
  if (_13 != 0) goto <D.3634>; else goto <D.3632>;
  <D.3632>:
  <D.3640>:
  return;
}


