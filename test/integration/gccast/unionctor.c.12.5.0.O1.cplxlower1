
;; Function c_full (c_full, funcdef_no=0, decl_uid=3641, cgraph_uid=1, symbol_order=0)

int c_full (struct L * dst)
{
  struct L D.3643;
  int _5;

  <bb 2> [local count: 1073741824]:
  D.3643 = *lC0;
  _5 = copy (dst_3(D), &D.3643);
  D.3643 ={v} {CLOBBER(eol)};
  return _5;

}



;; Function c_small (c_small, funcdef_no=1, decl_uid=3645, cgraph_uid=2, symbol_order=1)

int c_small (struct S * dst)
{
  struct S D.3647;
  int _6;

  <bb 2> [local count: 1073741824]:
  D.3647 = {};
  D.3647.u.c = 120;
  _6 = copy (dst_4(D), &D.3647);
  D.3647 ={v} {CLOBBER(eol)};
  return _6;

}



;; Function c_dimode (c_dimode, funcdef_no=2, decl_uid=3649, cgraph_uid=3, symbol_order=2)

int c_dimode (struct D * dst)
{
  struct D D.3651;
  int _6;

  <bb 2> [local count: 1073741824]:
  D.3651 = {};
  D.3651.u.c = 121;
  _6 = copy (dst_4(D), &D.3651);
  D.3651 ={v} {CLOBBER(eol)};
  return _6;

}



;; Function c_empty (c_empty, funcdef_no=3, decl_uid=3653, cgraph_uid=4, symbol_order=3)

int c_empty (struct E * dst)
{
  struct E D.3655;
  int _6;

  <bb 2> [local count: 1073741824]:
  D.3655 = {};
  D.3655.a = 5;
  _6 = copy (dst_4(D), &D.3655);
  D.3655 ={v} {CLOBBER(eol)};
  return _6;

}



;; Function c_local (c_local, funcdef_no=4, decl_uid=3657, cgraph_uid=5, symbol_order=4)

void c_local ()
{
  struct L l;

  <bb 2> [local count: 1073741824]:
  l = *lC1;
  use (&l);
  l ={v} {CLOBBER(eol)};
  return;

}



;; Function caller (caller, funcdef_no=6, decl_uid=3674, cgraph_uid=7, symbol_order=6)

int caller (const struct L * const * codecs, struct L * dst, int n)
{
  const struct L * p;
  const struct L * best;
  int nb;
  struct L D.3732;
  int i;
  int r;
  long unsigned int _1;
  long unsigned int _2;
  const struct L * const * _3;
  const struct L * _4;
  int _16;
  int _17;
  int _22;
  int _23;
  int _36;
  int _42;

  <bb 2> [local count: 118111600]:
  if (n_9(D) > 0)
    goto <bb 3>; [89.00%]
  else
    goto <bb 11>; [11.00%]

  <bb 3> [local count: 955630200]:
  # r_37 = PHI <r_14(10), 0(2)>
  # i_39 = PHI <i_15(10), 0(2)>
  _1 = (long unsigned int) i_39;
  _2 = _1 * 8;
  _3 = codecs_10(D) + _2;
  _4 = *_3;
  if (_4 == 0B)
    goto <bb 5>; [9.81%]
  else
    goto <bb 4>; [90.19%]

  <bb 4> [local count: 861882878]:
  # p_33 = PHI <_4(3)>
  _36 = p_33->nb;
  if (_36 != 0)
    goto <bb 6>; [89.00%]
  else
    goto <bb 9>; [11.00%]

  <bb 5> [local count: 93747324]:
  D.3732 = *lC0;
  _16 = copy (dst_11(D), &D.3732);
  D.3732 ={v} {CLOBBER(eol)};
  goto <bb 10>; [100.00%]

  <bb 6> [local count: 6973416052]:
  # _42 = PHI <_17(8), _36(4)>
  # nb_43 = PHI <nb_25(8), 0(4)>
  # p_44 = PHI <p_20(8), p_33(4)>
  # best_45 = PHI <best_24(8), best_26(D)(4)>
  if (_42 > nb_43)
    goto <bb 7>; [50.00%]
  else
    goto <bb 8>; [50.00%]

  <bb 7> [local count: 3486708023]:

  <bb 8> [local count: 6973416052]:
  # best_24 = PHI <best_45(6), p_44(7)>
  # nb_25 = PHI <nb_43(6), _42(7)>
  p_20 = p_44 + 24;
  _17 = p_20->nb;
  if (_17 != 0)
    goto <bb 6>; [89.00%]
  else
    goto <bb 9>; [11.00%]

  <bb 9> [local count: 861882877]:
  # best_46 = PHI <best_24(8), best_26(D)(4)>
  _22 = copy (dst_11(D), best_46);

  <bb 10> [local count: 955630200]:
  # _23 = PHI <_16(5), _22(9)>
  r_14 = r_37 + _23;
  i_15 = i_39 + 1;
  if (n_9(D) > i_15)
    goto <bb 3>; [89.00%]
  else
    goto <bb 11>; [11.00%]

  <bb 11> [local count: 118111600]:
  # r_38 = PHI <r_14(10), 0(2)>
  return r_38;

}


