
;; Function setup_graph (setup_graph, funcdef_no=1, decl_uid=4076, cgraph_uid=2, symbol_order=1)

int setup_graph (int k, const char * spec)
{
  int ret;
  void * g;
  void * i;
  void * o;
  char buf[64];
  char args[512];
  int D.4112;

  o = alloc_io ();
  i = alloc_io ();
  g = alloc_graph ();
  if (o == 0B) goto <D.4106>; else goto <D.4108>;
  <D.4108>:
  if (i == 0B) goto <D.4106>; else goto <D.4109>;
  <D.4109>:
  if (g == 0B) goto <D.4106>; else goto <D.4107>;
  <D.4106>:
  ret = -12;
  // predicted unlikely by goto predictor.
  goto end;
  <D.4107>:
  __builtin_snprintf (&args, 512, "k=%d:%s", k, spec);
  __builtin_snprintf (&buf, 64, "%d", k);
  ret = configure (g, &args);
  if (ret >= 0) goto <D.4110>; else goto <D.4111>;
  <D.4110>:
  ret = configure (g, &buf);
  <D.4111>:
  end:
  release (i);
  release (o);
  D.4112 = ret;
  goto <D.4114>;
  <D.4114>:
  args = {CLOBBER(eol)};
  buf = {CLOBBER(eol)};
  goto <D.4113>;
  <D.4113>:
  return D.4112;
}



;; Function setup_all (setup_all, funcdef_no=2, decl_uid=4086, cgraph_uid=3, symbol_order=2)

int setup_all (struct ctx * c)
{
  int ret;
  unsigned int i;
  int D.4117;

  i = 0;
  goto <D.4093>;
  <D.4092>:
  i.0_1 = (int) i;
  ret = setup_graph (i.0_1, "spec");
  if (ret != 0) goto <D.4115>; else goto <D.4116>;
  <D.4115>:
  D.4117 = ret;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4118>;
  <D.4116>:
  i = i + 1;
  <D.4093>:
  _2 = c->n;
  if (i < _2) goto <D.4092>; else goto <D.4090>;
  <D.4090>:
  D.4117 = 0;
  goto <D.4118>;
  <D.4118>:
  return D.4117;
}



;; Function main (main, funcdef_no=3, decl_uid=4095, cgraph_uid=4, symbol_order=3)

int main ()
{
  int ret;
  char msg[1024];
  unsigned int i;
  struct ctx * c;
  int D.4121;

  c = get_ctx ();
  ret = setup_all (c);
  _1 = c->n;
  __builtin_snprintf (&msg, 1024, "%u streams", _1);
  puts (&msg);
  if (ret < 0) goto <D.4119>; else goto <D.4120>;
  <D.4119>:
  D.4121 = 1;
  // predicted unlikely by early return (on trees) predictor.
  goto <D.4123>;
  <D.4120>:
  i = 0;
  goto <D.4104>;
  <D.4103>:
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
  <D.4104>:
  _11 = c->n;
  if (i < _11) goto <D.4103>; else goto <D.4101>;
  <D.4101>:
  D.4121 = 0;
  goto <D.4123>;
  <D.4123>:
  msg = {CLOBBER(eol)};
  goto <D.4122>;
  D.4121 = 0;
  goto <D.4122>;
  <D.4122>:
  return D.4121;
}


