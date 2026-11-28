
;; Function f (f, funcdef_no=0, decl_uid=3610, cgraph_uid=1, symbol_order=0)

void f (char * * argv, int j)
{
  char d;
  char c;
  long unsigned int i;
  long unsigned int n;
  char * s;
  long unsigned int _1;
  long unsigned int _2;
  char * * _3;
  _Bool _4;
  _Bool _5;
  _Bool _6;
  char * _7;
  char _8;
  int _9;
  _Bool _21;
  _Bool _22;

  <bb 2> [local count: 389367896]:
  _1 = (long unsigned int) j_12(D);
  _2 = _1 * 8;
  _3 = argv_13(D) + _2;
  s_15 = *_3;
  n_16 = strlen (s_15);
  c_17 = *s_15;
  d_18 = MEM[(char *)s_15 + 1B];
  _4 = c_17 == 45;
  _5 = d_18 == 47;
  _6 = _4 | _5;
  _21 = n_16 > 1;
  _22 = _6 & _21;
  if (_22 != 0)
    goto <bb 3>; [29.50%]
  else
    goto <bb 7>; [70.50%]

  <bb 3> [local count: 114863530]:
  if (n_16 != 0)
    goto <bb 4>; [94.50%]
  else
    goto <bb 6>; [5.50%]

  <bb 4> [local count: 1014686025]:
  # i_24 = PHI <i_19(5), 0(3)>
  _7 = s_15 + i_24;
  _8 = *_7;
  if (_8 == 58)
    goto <bb 6>; [5.50%]
  else
    goto <bb 5>; [94.50%]

  <bb 5> [local count: 958878294]:
  i_19 = i_24 + 1;
  if (n_16 > i_19)
    goto <bb 4>; [94.50%]
  else
    goto <bb 6>; [5.50%]

  <bb 6> [local count: 114863531]:
  # i_25 = PHI <i_24(4), i_19(5), 0(3)>
  _9 = (int) i_25;
  use (_9);

  <bb 7> [local count: 389367898]:
  return;

}


