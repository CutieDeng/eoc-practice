
;; Function teardown (teardown, funcdef_no=2, decl_uid=4471, cgraph_uid=5, symbol_order=4) (executed once)

__attribute__((destructor))
void teardown ()
{
  <bb 2> [local count: 1073741824]:
  ready = 0;
  return;

}



;; Function is_ready (is_ready, funcdef_no=3, decl_uid=4489, cgraph_uid=6, symbol_order=5)

int is_ready ()
{
  int _2;

  <bb 2> [local count: 1073741824]:
  _2 = ready;
  return _2;

}



;; Function _sub_I_65535_0 (_sub_I_65535_0, funcdef_no=4, decl_uid=4512, cgraph_uid=10, symbol_order=9)

void _sub_I_65535_0 ()
{
  <bb 2> [local count: 1073741824]:
  __cxa_atexit (teardown, 0B, &__dso_handle);
  return;

}



;; Function _sub_I_65535_1 (_sub_I_65535_1, funcdef_no=5, decl_uid=4514, cgraph_uid=11, symbol_order=10) (executed once)

void _sub_I_65535_1 ()
{
  int ok;
  int i;
  const char * v;
  int ready.0_4;
  int count.1_5;
  const char * iftmp.2_9;
  const char * * table.3_10;
  long unsigned int _11;
  long unsigned int _12;
  const char * * _13;
  const char * iftmp.2_14;
  const char * * table.4_15;
  const char * * _16;
  const char * _17;
  _Bool _18;
  int _19;

  <bb 2> [local count: 1073741824]:
  ready.0_4 = ready;
  if (ready.0_4 == 0)
    goto <bb 3>; [33.00%]
  else
    goto <bb 8>; [67.00%]

  <bb 3> [local count: 354334800]:
  count.1_5 = count;
  if (count.1_5 > 0)
    goto <bb 4>; [89.00%]
  else
    goto <bb 7>; [11.00%]

  <bb 4> [local count: 2866890672]:
  # i_31 = PHI <i_22(6), 0(3)>
  # ok_32 = PHI <ok_21(6), 1(3)>
  v_8 = lookup (i_31);
  if (v_8 != 0B)
    goto <bb 5>; [53.47%]
  else
    goto <bb 6>; [46.53%]

  <bb 5> [local count: 1532926440]:
  iftmp.2_9 = copy (v_8);

  <bb 6> [local count: 2866890672]:
  # iftmp.2_14 = PHI <0B(4), iftmp.2_9(5)>
  table.3_10 = table;
  _11 = (long unsigned int) i_31;
  _12 = _11 * 8;
  _13 = table.3_10 + _12;
  *_13 = iftmp.2_14;
  table.4_15 = table;
  _16 = table.4_15 + _12;
  _17 = *_16;
  _18 = _17 != 0B;
  _19 = (int) _18;
  ok_21 = _19 & ok_32;
  i_22 = i_31 + 1;
  if (count.1_5 > i_22)
    goto <bb 4>; [89.00%]
  else
    goto <bb 7>; [11.00%]

  <bb 7> [local count: 354334800]:
  # ok_33 = PHI <ok_21(6), 1(3)>
  ready = ok_33;

  <bb 8> [local count: 1073741824]:
  _sub_I_65535_0 ();
  return;

}


