
;; Function setup_graph (setup_graph, funcdef_no=1, decl_uid=4933, cgraph_uid=2, symbol_order=1)

int setup_graph (int k, const char * spec)
{
  int ret;
  void * g;
  void * i;
  void * o;
  char buf[64];
  char args[512];
  int D.4969;

  o = alloc_io ();
  i = alloc_io ();
  g = alloc_graph ();
  if (o == 0B) goto <D.4963>; else goto <D.4965>;
  <D.4965>:
  if (i == 0B) goto <D.4963>; else goto <D.4966>;
  <D.4966>:
  if (g == 0B) goto <D.4963>; else goto <D.4964>;
  <D.4963>:
  ret = -12;
  // predicted unlikely by goto predictor.
  goto end;
  <D.4964>:
  __builtin_snprintf (&args, 512, "k=%d:%s", k, spec);
  __builtin_snprintf (&buf, 64, "%d", k);
  ret = configure (g, &args);
  if (ret >= 0) goto <D.4967>; else goto <D.4968>;
  <D.4967>:
  ret = configure (g, &buf);
  <D.4968>:
  end:
  release (i);
  release (o);
  D.4969 = ret;
  goto <D.4971>;
  <D.4971>:
  args = {CLOBBER(eos)};
  buf = {CLOBBER(eos)};
  goto <D.4970>;
  <D.4970>:
  return D.4969;
}



;; Function setup_all (setup_all, funcdef_no=2, decl_uid=4943, cgraph_uid=3, symbol_order=2)

int setup_all (struct ctx * c)
{
  int ret;
  unsigned int i;
  int D.4974;

  i = 0;
  goto <D.4950>;
  <D.4949>:
  i.0_1 = (int) i;
  ret = setup_graph (i.0_1, "spec");
  if (ret != 0) goto <D.4972>; else goto <D.4973>;
  <D.4972>:
  D.4974 = ret;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4975>;
  <D.4973>:
  i = i + 1;
  <D.4950>:
  _2 = c->n;
  if (i < _2) goto <D.4949>; else goto <D.4947>;
  <D.4947>:
  D.4974 = 0;
  goto <D.4975>;
  <D.4975>:
  return D.4974;
}



;; Function main (main, funcdef_no=3, decl_uid=4952, cgraph_uid=4, symbol_order=3)

int main ()
{
  int ret;
  char msg[1024];
  unsigned int i;
  struct ctx * c;
  int D.4978;

  c = get_ctx ();
  ret = setup_all (c);
  _1 = c->n;
  __builtin_snprintf (&msg, 1024, "%u streams", _1);
  puts (&msg);
  if (ret < 0) goto <D.4976>; else goto <D.4977>;
  <D.4976>:
  D.4978 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4980>;
  <D.4977>:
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
  D.4978 = 0;
  goto <D.4980>;
  <D.4980>:
  msg = {CLOBBER(eos)};
  goto <D.4979>;
  D.4978 = 0;
  goto <D.4979>;
  <D.4979>:
  return D.4978;
}


