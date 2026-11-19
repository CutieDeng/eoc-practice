
;; Function logp (logp, funcdef_no=1, decl_uid=3634, cgraph_uid=2, symbol_order=1)

void logp (const struct tb * t, long int a, long int b, long int c)
{
  char z[32];
  char y[32];
  char x[32];
  char * _10;
  char * _11;
  char * _12;

  <bb 2> [local count: 1073741824]:
  _12 = fmt2 (&x, a_2(D), *t_3(D));
  _11 = fmt2 (&y, b_4(D), *t_3(D));
  _10 = fmt2 (&z, c_5(D), *t_3(D));
  out ("x", _12, _11, _10);
  x ={v} {CLOBBER(eol)};
  y ={v} {CLOBBER(eol)};
  z ={v} {CLOBBER(eol)};
  return;

}



;; Function loop_nb (loop_nb, funcdef_no=2, decl_uid=3641, cgraph_uid=3, symbol_order=2)

int loop_nb (struct ctx * c, int * m)
{
  int i;
  int s;
  long unsigned int _1;
  long unsigned int _2;
  int * _3;
  int _4;
  unsigned int _5;
  unsigned int i.0_6;
  unsigned int _16;

  <bb 2> [local count: 118111600]:
  _16 = c_10(D)->nb;
  if (_16 != 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 3> [local count: 955630225]:
  # s_18 = PHI <s_12(3), 0(2)>
  # i_20 = PHI <i_13(3), 0(2)>
  _1 = (long unsigned int) i_20;
  _2 = _1 * 4;
  _3 = m_11(D) + _2;
  _4 = *_3;
  s_12 = _4 + s_18;
  i_13 = i_20 + 1;
  _5 = c_10(D)->nb;
  i.0_6 = (unsigned int) i_13;
  if (_5 > i.0_6)
    goto <bb 3>; [89.00%]
  else
    goto <bb 4>; [11.00%]

  <bb 4> [local count: 118111600]:
  # s_19 = PHI <s_12(3), 0(2)>
  return s_19;

}



;; Function open_pb (open_pb, funcdef_no=3, decl_uid=3650, cgraph_uid=4, symbol_order=3)

int open_pb (int flag)
{
  void * * p;
  struct ctx * c;
  int _8;

  <bb 2> [local count: 1073741824]:
  c_3 = gctx;
  p_4 = &c_3->pb;
  if (flag_5(D) != 0)
    goto <bb 3>; [33.00%]
  else
    goto <bb 4>; [67.00%]

  <bb 3> [local count: 354334800]:
  sink (p_4);

  <bb 4> [local count: 1073741824]:
  _8 = open_io (p_4);
  return _8;

}


