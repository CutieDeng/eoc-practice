
;; Function set_tb (set_tb, funcdef_no=0, decl_uid=4476, cgraph_uid=1, symbol_order=0)

void set_tb (struct ctx * c, int k)
{
  struct pair D.4478 = {.a=1, .b=_1};

  _1 = c->rate;
  c->tb.a = 1;
  c->tb.b = _1;
  D.4478 = {CLOBBER(eos)};
  if (k != 0) goto <D.4494>; else goto <D.4495>;
  <D.4494>:
  _2 = c->flags;
  _3 = _2 | 4;
  c->flags = _3;
  <D.4495>:
  return;
}



;; Function set_q (set_q, funcdef_no=1, decl_uid=4481, cgraph_uid=2, symbol_order=1)

void set_q (struct ctx * c, int v)
{
  struct quad D.4483 = {};

  c->q = {};
  c->q.b = v;
  D.4483 = {CLOBBER(eos)};
  return;
}



;; Function pick_rate (pick_rate, funcdef_no=2, decl_uid=4486, cgraph_uid=3, symbol_order=2)

void pick_rate (struct ctx * c, const int * const * rates)
{
  int i;

  _1 = *rates;
  if (_1 != 0B) goto <D.4496>; else goto <D.4497>;
  <D.4496>:
  _2 = *rates;
  _3 = *_2;
  c->rate = _3;
  i = 0;
  goto <D.4492>;
  <D.4491>:
  _4 = *rates;
  _5 = (long unsigned int) i;
  _6 = _5 * 4;
  _7 = _4 + _6;
  _8 = *_7;
  if (_8 == 44100) goto <D.4498>; else goto <D.4499>;
  <D.4498>:
  c->rate = 44100;
  <D.4499>:
  i = i + 1;
  <D.4492>:
  _9 = *rates;
  _10 = (long unsigned int) i;
  _11 = _10 * 4;
  _12 = _9 + _11;
  _13 = *_12;
  if (_13 != 0) goto <D.4491>; else goto <D.4489>;
  <D.4489>:
  <D.4497>:
  return;
}


