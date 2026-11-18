
;; Function capture (capture, funcdef_no=0, decl_uid=3610, cgraph_uid=1, symbol_order=0)

int capture (const char * const * names, const char * * saved)
{
  const char * v;
  long unsigned int it;
  int status;
  long unsigned int _1;
  const char * const * _2;
  const char * _3;
  const char * * _4;
  _Bool _5;
  int _6;
  const char * iftmp.0_9;
  const char * iftmp.0_17;

  <bb 2> [local count: 357878152]:

  <bb 3> [local count: 715863673]:
  # status_25 = PHI <status_20(5), 1(2)>
  # it_27 = PHI <it_21(5), 0(2)>
  _1 = it_27 * 8;
  _2 = names_13(D) + _1;
  _3 = *_2;
  v_15 = lookup (_3);
  if (v_15 != 0B)
    goto <bb 4>; [53.47%]
  else
    goto <bb 5>; [46.53%]

  <bb 4> [local count: 382772305]:
  iftmp.0_17 = dup (v_15);

  <bb 5> [local count: 715863673]:
  # iftmp.0_9 = PHI <iftmp.0_17(4), 0B(3)>
  _4 = saved_18(D) + _1;
  *_4 = iftmp.0_9;
  _5 = iftmp.0_9 != 0B;
  _6 = (int) _5;
  status_20 = _6 & status_25;
  it_21 = it_27 + 1;
  if (it_21 <= 1)
    goto <bb 3>; [66.67%]
  else
    goto <bb 6>; [33.33%]

  <bb 6> [local count: 357878152]:
  # status_26 = PHI <status_20(5)>
  return status_26;

}


