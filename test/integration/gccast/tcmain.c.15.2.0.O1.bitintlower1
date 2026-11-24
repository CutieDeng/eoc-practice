
;; Function main (main, funcdef_no=3, decl_uid=4952, cgraph_uid=4, symbol_order=3) (executed once)

int main ()
{
  char args[512];
  char buf[64];
  void * o;
  void * i;
  void * g;
  int ret;
  unsigned int i;
  char msg[1024];
  unsigned int i;
  struct ctx * c;
  unsigned int _1;
  struct st * _2;
  long unsigned int _3;
  long unsigned int _4;
  struct st * _5;
  void * * _6;
  long unsigned int _7;
  void * * _8;
  void * _9;
  unsigned int _10;
  int _12;
  unsigned int _18;
  int i.0_26;
  unsigned int _29;
  int _30;
  _Bool _34;
  _Bool _35;
  _Bool _36;
  _Bool _54;
  _Bool _55;
  unsigned int _58;

  <bb 2> [local count: 160390549]:
  c_17 = get_ctx ();
  _58 = c_17->n;
  if (_58 != 0)
    goto <bb 3>; [94.50%]
  else
    goto <bb 8>; [5.50%]

  <bb 3> [local count: 1416864418]:
  # i_61 = PHI <i_28(7), 0(2)>
  i.0_26 = (int) i_61;
  o_31 = alloc_io ();
  i_32 = alloc_io ();
  g_33 = alloc_graph ();
  _34 = o_31 == 0B;
  _35 = i_32 == 0B;
  _36 = _34 | _35;
  _55 = g_33 == 0B;
  _54 = _36 | _55;
  if (_54 != 0)
    goto <bb 6>; [1.94%]
  else
    goto <bb 4>; [98.06%]

  <bb 4> [local count: 1389369661]:
  __builtin_snprintf (&args, 512, "k=%d:%s", i.0_26, "spec");
  __builtin_snprintf (&buf, 64, "%d", i.0_26);
  ret_37 = configure (g_33, &args);
  if (ret_37 >= 0)
    goto <bb 5>; [41.48%]
  else
    goto <bb 6>; [58.52%]

  <bb 5> [local count: 576310540]:
  ret_38 = configure (g_33, &buf);

  <bb 6> [local count: 1416864418]:
  # ret_39 = PHI <-12(3), ret_37(4), ret_38(5)>
end:
  release (i_32);
  release (o_31);
  args ={v} {CLOBBER(eos)};
  buf ={v} {CLOBBER(eos)};
  if (ret_39 != 0)
    goto <bb 8>; [5.50%]
  else
    goto <bb 7>; [94.50%]

  <bb 7> [local count: 1338936877]:
  i_28 = i_61 + 1;
  _29 = c_17->n;
  if (i_28 < _29)
    goto <bb 3>; [94.50%]
  else
    goto <bb 8>; [5.50%]

  <bb 8> [local count: 160390550]:
  # _30 = PHI <ret_39(6), 0(7), 0(2)>
  _1 = c_17->n;
  __builtin_snprintf (&msg, 1024, "%u streams", _1);
  puts (&msg);
  if (_30 < 0)
    goto <bb 11>; [26.36%]
  else
    goto <bb 9>; [73.64%]

  <bb 9> [local count: 118111601]:
  _18 = c_17->n;
  if (_18 != 0)
    goto <bb 10>; [89.00%]
  else
    goto <bb 11>; [11.00%]

  <bb 10> [local count: 955630225]:
  # i_59 = PHI <i_23(10), 0(9)>
  _2 = c_17->s;
  _3 = (long unsigned int) i_59;
  _4 = _3 * 12;
  _5 = _2 + _4;
  _6 = c_17->items;
  _7 = _3 * 8;
  _8 = _6 + _7;
  _9 = *_8;
  use_st (_5, _9);
  i_23 = i_59 + 1;
  _10 = c_17->n;
  if (_10 > i_23)
    goto <bb 10>; [89.00%]
  else
    goto <bb 11>; [11.00%]

  <bb 11> [local count: 160390549]:
  # _12 = PHI <1(8), 0(10), 0(9)>
  msg ={v} {CLOBBER(eos)};
  return _12;

}


