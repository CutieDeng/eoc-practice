
;; Function main (main, funcdef_no=3, decl_uid=4952, cgraph_uid=4, symbol_order=3)

int main ()
{
  int ret;
  char msg[1024];
  unsigned int i;
  struct ctx * c;
  int D.4965;

  c = get_ctx ();
  ret = setup_all (c);
  _1 = c->n;
  __builtin_snprintf (&msg, 1024, "%u streams", _1);
  puts (&msg);
  if (ret < 0) goto <D.4963>; else goto <D.4964>;
  <D.4963>:
  D.4965 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4967>;
  <D.4964>:
  i = 0;
  goto <D.4961>;
  <D.4960>:
  _2 = c->s;
  _3 = (long unsigned int) i;
  _4 = _3 * 12;
  _5 = _2 + _4;
  _6 = c->items;
  _7 = (long unsigned int) i;
  _8 = _7 * 8;
  _9 = _6 + _8;
  _10 = *_9;
  use_st (_5, _10);
  i = i + 1;
  <D.4961>:
  _11 = c->n;
  if (i < _11) goto <D.4960>; else goto <D.4958>;
  <D.4958>:
  D.4965 = 0;
  goto <D.4967>;
  <D.4967>:
  msg = {CLOBBER(eos)};
  goto <D.4966>;
  D.4965 = 0;
  goto <D.4966>;
  <D.4966>:
  return D.4965;
}



;; Function setup_all (setup_all, funcdef_no=2, decl_uid=4943, cgraph_uid=3, symbol_order=2)

int setup_all (struct ctx * c)
{
  int ret;
  unsigned int i;
  int D.4970;

  i = 0;
  goto <D.4950>;
  <D.4949>:
  i.0_1 = (int) i;
  ret = setup_graph (i.0_1, "spec");
  if (ret != 0) goto <D.4968>; else goto <D.4969>;
  <D.4968>:
  D.4970 = ret;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4971>;
  <D.4969>:
  i = i + 1;
  <D.4950>:
  _2 = c->n;
  if (i < _2) goto <D.4949>; else goto <D.4947>;
  <D.4947>:
  D.4970 = 0;
  goto <D.4971>;
  <D.4971>:
  return D.4970;
}



;; Function setup_graph (setup_graph, funcdef_no=1, decl_uid=4933, cgraph_uid=2, symbol_order=1)

int setup_graph (int k, const char * spec)
{
  int ret;
  void * g;
  void * i;
  void * o;
  char buf[64];
  char args[512];
  int D.4977;

  o = alloc_io ();
  i = alloc_io ();
  g = alloc_graph ();
  _1 = o == 0B;
  _2 = i == 0B;
  _3 = _1 | _2;
  if (_3 != 0) goto <D.4972>; else goto <D.4974>;
  <D.4974>:
  if (g == 0B) goto <D.4972>; else goto <D.4973>;
  <D.4972>:
  ret = -12;
  // predicted unlikely by goto predictor.
  goto end;
  <D.4973>:
  __builtin_snprintf (&args, 512, "k=%d:%s", k, spec);
  __builtin_snprintf (&buf, 64, "%d", k);
  ret = configure (g, &args);
  if (ret >= 0) goto <D.4975>; else goto <D.4976>;
  <D.4975>:
  ret = configure (g, &buf);
  <D.4976>:
  end:
  release (i);
  release (o);
  D.4977 = ret;
  goto <D.4979>;
  <D.4979>:
  args = {CLOBBER(eos)};
  buf = {CLOBBER(eos)};
  goto <D.4978>;
  <D.4978>:
  return D.4977;
}


