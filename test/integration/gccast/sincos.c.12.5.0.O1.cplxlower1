
;; Function s1 (s1, funcdef_no=0, decl_uid=3606, cgraph_uid=1, symbol_order=1)

double s1 (double x)
{
  double _1;
  double _2;
  double _4;

  <bb 2> [local count: 1073741824]:
  _1 = __builtin_sin (x_3(D));
  _2 = __builtin_cos (x_3(D));
  _4 = _1 + _2;
  return _4;

}



;; Function s2 (s2, funcdef_no=1, decl_uid=3609, cgraph_uid=2, symbol_order=2)

float s2 (float x)
{
  float _1;
  float _2;
  float _4;

  <bb 2> [local count: 1073741824]:
  _1 = __builtin_sinf (x_3(D));
  _2 = __builtin_cosf (x_3(D));
  _4 = _1 * _2;
  return _4;

}



;; Function s3 (s3, funcdef_no=2, decl_uid=3613, cgraph_uid=3, symbol_order=3)

double s3 (double x, int c)
{
  double a;
  double _1;

  <bb 2> [local count: 1073741824]:
  a_4 = __builtin_sin (x_3(D));
  if (c_5(D) != 0)
    goto <bb 3>; [50.00%]
  else
    goto <bb 4>; [50.00%]

  <bb 3> [local count: 536870913]:
  _1 = __builtin_cos (x_3(D));
  a_6 = _1 + a_4;

  <bb 4> [local count: 1073741824]:
  # a_2 = PHI <a_4(2), a_6(3)>
  return a_2;

}



;; Function s4 (s4, funcdef_no=3, decl_uid=3618, cgraph_uid=4, symbol_order=4)

double s4 (double x, int c)
{
  double a;

  <bb 2> [local count: 1073741824]:
  if (c_2(D) != 0)
    goto <bb 3>; [50.00%]
  else
    goto <bb 4>; [50.00%]

  <bb 3> [local count: 536870913]:
  a_5 = __builtin_sin (x_3(D));
  goto <bb 5>; [100.00%]

  <bb 4> [local count: 536870913]:
  a_4 = __builtin_cos (x_3(D));

  <bb 5> [local count: 1073741824]:
  # a_1 = PHI <a_5(3), a_4(4)>
  return a_1;

}



;; Function s5 (s5, funcdef_no=4, decl_uid=3622, cgraph_uid=5, symbol_order=5)

double s5 (double x)
{
  double _1;
  double _2;
  double _3;
  double _5;

  <bb 2> [local count: 1073741824]:
  _1 = __builtin_sin (x_4(D));
  _2 = _1 * 2.0e+0;
  _3 = __builtin_cos (x_4(D));
  _5 = _2 + _3;
  return _5;

}



;; Function s6 (s6, funcdef_no=5, decl_uid=3625, cgraph_uid=6, symbol_order=6)

double s6 (double y)
{
  double x;
  double _1;
  double _2;
  double _5;

  <bb 2> [local count: 1073741824]:
  x_4 = y_3(D) * 2.0e+0;
  _1 = __builtin_cos (x_4);
  _2 = __builtin_sin (x_4);
  _5 = _1 - _2;
  return _5;

}



;; Function s7 (s7, funcdef_no=6, decl_uid=3629, cgraph_uid=7, symbol_order=7)

double s7 (double x)
{
  double a;
  double _1;
  double _6;

  <bb 2> [local count: 1073741824]:
  a_3 = __builtin_sin (x_2(D));
  g = a_3;
  _1 = __builtin_cos (x_2(D));
  _6 = _1 + a_3;
  return _6;

}



;; Function s8 (s8, funcdef_no=7, decl_uid=3633, cgraph_uid=8, symbol_order=8)

long double s8 (long double x)
{
  long double _1;
  long double _2;
  long double _4;

  <bb 2> [local count: 1073741824]:
  _1 = __builtin_sinl (x_3(D));
  _2 = __builtin_cosl (x_3(D));
  _4 = _1 / _2;
  return _4;

}



;; Function s9 (s9, funcdef_no=8, decl_uid=3637, cgraph_uid=9, symbol_order=9)

double s9 (double x, int c)
{
  double _1;
  double _2;
  double _3;
  double _6;

  <bb 2> [local count: 1073741824]:
  if (c_4(D) != 0)
    goto <bb 3>; [34.00%]
  else
    goto <bb 4>; [66.00%]

  <bb 3> [local count: 365072224]:
  _1 = __builtin_sin (x_5(D));
  _2 = __builtin_cos (x_5(D));
  _6 = _1 * _2;

  <bb 4> [local count: 1073741824]:
  # _3 = PHI <_6(3), 0.0(2)>
  return _3;

}



;; Function s10 (s10, funcdef_no=9, decl_uid=3642, cgraph_uid=10, symbol_order=10)

double s10 (double a, double b, int c)
{
  double _1;
  double _2;
  double iftmp.0_3;
  double _7;

  <bb 2> [local count: 1073741824]:
  if (c_4(D) != 0)
    goto <bb 4>; [50.00%]
  else
    goto <bb 3>; [50.00%]

  <bb 3> [local count: 536870913]:

  <bb 4> [local count: 1073741824]:
  # iftmp.0_3 = PHI <a_6(D)(2), b_5(D)(3)>
  _1 = __builtin_sin (iftmp.0_3);
  _2 = __builtin_cos (iftmp.0_3);
  _7 = _1 - _2;
  return _7;

}



;; Function s11 (s11, funcdef_no=10, decl_uid=3646, cgraph_uid=11, symbol_order=11)

double s11 (double x)
{
  double _1;
  double _3;

  <bb 2> [local count: 1073741824]:
  _1 = __builtin_sin (x_2(D));
  _3 = _1 * _1;
  return _3;

}



;; Function s12 (s12, funcdef_no=11, decl_uid=3650, cgraph_uid=12, symbol_order=12)

double s12 (double x, int c)
{
  double r;
  double _1;
  double _2;

  <bb 2> [local count: 1073741824]:
  r_5 = __builtin_cos (x_4(D));
  if (c_6(D) != 0)
    goto <bb 3>; [50.00%]
  else
    goto <bb 4>; [50.00%]

  <bb 3> [local count: 536870913]:
  _1 = __builtin_sin (x_4(D));
  r_8 = _1 * r_5;
  goto <bb 5>; [100.00%]

  <bb 4> [local count: 536870913]:
  _2 = __builtin_sin (x_4(D));
  r_7 = r_5 - _2;

  <bb 5> [local count: 1073741824]:
  # r_3 = PHI <r_8(3), r_7(4)>
  return r_3;

}



;; Function s13 (s13, funcdef_no=12, decl_uid=3655, cgraph_uid=13, symbol_order=13)

double s13 (double x, int c)
{
  double r;
  double _1;
  double _6;

  <bb 2> [local count: 1073741824]:
  if (c_3(D) != 0)
    goto <bb 3>; [50.00%]
  else
    goto <bb 4>; [50.00%]

  <bb 3> [local count: 536870913]:
  r_5 = __builtin_sin (x_4(D));

  <bb 4> [local count: 1073741824]:
  # r_2 = PHI <1.0e+0(2), r_5(3)>
  _1 = __builtin_cos (x_4(D));
  _6 = _1 + r_2;
  return _6;

}



;; Function s14 (s14, funcdef_no=13, decl_uid=3660, cgraph_uid=14, symbol_order=14)

double s14 (float f, double * a)
{
  double t;
  int n;
  long unsigned int _1;
  long unsigned int _2;
  double * _3;
  double _4;
  double _5;
  double _6;
  double _11;

  <bb 2> [local count: 357878152]:

  <bb 3> [local count: 715863673]:
  # n_18 = PHI <n_15(3), 0(2)>
  t_12 = (double) f_10(D);
  _1 = (long unsigned int) n_18;
  _2 = _1 * 8;
  _3 = a_13(D) + _2;
  *_3 = t_12;
  n_15 = n_18 + 1;
  if (n_15 <= 1)
    goto <bb 3>; [66.67%]
  else
    goto <bb 4>; [33.33%]

  <bb 4> [local count: 357878152]:
  _4 = (double) f_10(D);
  _5 = __builtin_sin (_4);
  _6 = __builtin_cos (_4);
  _11 = _5 + _6;
  return _11;

}



;; Function s15 (s15, funcdef_no=14, decl_uid=3670, cgraph_uid=15, symbol_order=15)

double s15 (float f, double * a)
{
  double t;
  int n;
  long unsigned int _1;
  long unsigned int _2;
  double * _3;
  double _4;
  double _9;

  <bb 2> [local count: 357878152]:

  <bb 3> [local count: 715863673]:
  # n_16 = PHI <n_13(3), 0(2)>
  t_10 = (double) f_8(D);
  _1 = (long unsigned int) n_16;
  _2 = _1 * 8;
  _3 = a_11(D) + _2;
  *_3 = t_10;
  n_13 = n_16 + 1;
  if (n_13 <= 1)
    goto <bb 3>; [66.67%]
  else
    goto <bb 4>; [33.33%]

  <bb 4> [local count: 357878152]:
  _4 = (double) f_8(D);
  _9 = __builtin_sin (_4);
  return _9;

}



;; Function s16 (s16, funcdef_no=15, decl_uid=3681, cgraph_uid=16, symbol_order=16)

double s16 (float f, double * a, int c)
{
  double t;
  int n;
  long unsigned int _1;
  long unsigned int _2;
  double * _3;
  double _4;
  double _5;
  double _7;
  double _12;
  double _13;

  <bb 2> [local count: 357878152]:

  <bb 3> [local count: 715863673]:
  # n_20 = PHI <n_17(3), 0(2)>
  t_14 = (double) f_11(D);
  _1 = (long unsigned int) n_20;
  _2 = _1 * 8;
  _3 = a_15(D) + _2;
  *_3 = t_14;
  n_17 = n_20 + 1;
  if (n_17 <= 1)
    goto <bb 3>; [66.67%]
  else
    goto <bb 4>; [33.33%]

  <bb 4> [local count: 357878152]:
  if (c_10(D) != 0)
    goto <bb 5>; [34.00%]
  else
    goto <bb 6>; [66.00%]

  <bb 5> [local count: 121678573]:
  _4 = (double) f_11(D);
  _13 = __builtin_cos (_4);
  goto <bb 7>; [100.00%]

  <bb 6> [local count: 236199579]:
  _5 = (double) f_11(D);
  _12 = __builtin_sin (_5);

  <bb 7> [local count: 357878152]:
  # _7 = PHI <_13(5), _12(6)>
  return _7;

}



;; Function s17 (s17, funcdef_no=16, decl_uid=3692, cgraph_uid=17, symbol_order=17)

double s17 (float f, double * a, int c)
{
  double t;
  int n;
  double s;
  double _1;
  long unsigned int _2;
  long unsigned int _3;
  double * _4;
  double _5;
  double _6;
  double _14;

  <bb 2> [local count: 357878152]:
  if (c_10(D) != 0)
    goto <bb 3>; [50.00%]
  else
    goto <bb 4>; [50.00%]

  <bb 3> [local count: 178939076]:
  _1 = (double) f_11(D);
  s_12 = __builtin_sin (_1);

  <bb 4> [local count: 357878152]:
  # s_7 = PHI <0.0(2), s_12(3)>

  <bb 5> [local count: 715863673]:
  # n_21 = PHI <n_18(5), 0(4)>
  t_15 = (double) f_11(D);
  _2 = (long unsigned int) n_21;
  _3 = _2 * 8;
  _4 = a_16(D) + _3;
  *_4 = t_15;
  n_18 = n_21 + 1;
  if (n_18 <= 1)
    goto <bb 5>; [66.67%]
  else
    goto <bb 6>; [33.33%]

  <bb 6> [local count: 357878152]:
  _5 = (double) f_11(D);
  _6 = __builtin_cos (_5);
  _14 = _6 + s_7;
  return _14;

}



;; Function s18 (s18, funcdef_no=17, decl_uid=3703, cgraph_uid=18, symbol_order=18)

double s18 (float f, double * a)
{
  double t;
  int n;
  long unsigned int _1;
  long unsigned int _2;
  double * _3;
  double _4;
  double _5;
  double _6;
  double _7;
  double _13;

  <bb 2> [local count: 357878152]:

  <bb 3> [local count: 715863673]:
  # n_20 = PHI <n_17(5), 0(2)>
  t_14 = (double) f_12(D);
  _1 = (long unsigned int) n_20;
  _2 = _1 * 8;
  _3 = a_15(D) + _2;
  _4 = *_3;
  if (_4 < t_14)
    goto <bb 4>; [50.00%]
  else
    goto <bb 5>; [50.00%]

  <bb 4> [local count: 357931836]:
  *_3 = t_14;

  <bb 5> [local count: 715863673]:
  n_17 = n_20 + 1;
  if (n_17 <= 1)
    goto <bb 3>; [66.67%]
  else
    goto <bb 6>; [33.33%]

  <bb 6> [local count: 357878152]:
  _5 = (double) f_12(D);
  _6 = __builtin_sin (_5);
  _7 = __builtin_cos (_5);
  _13 = _6 * _7;
  return _13;

}



;; Function s19 (s19, funcdef_no=18, decl_uid=3713, cgraph_uid=19, symbol_order=19)

double s19 (float f, double * a)
{
  double t;
  int n;
  long unsigned int _1;
  long unsigned int _2;
  double * _3;
  double _4;
  double _9;

  <bb 2> [local count: 268435456]:

  <bb 3> [local count: 805306369]:
  # n_16 = PHI <n_13(3), 0(2)>
  t_10 = (double) f_8(D);
  _1 = (long unsigned int) n_16;
  _2 = _1 * 8;
  _3 = a_11(D) + _2;
  *_3 = t_10;
  n_13 = n_16 + 1;
  if (n_13 <= 2)
    goto <bb 3>; [75.00%]
  else
    goto <bb 4>; [25.00%]

  <bb 4> [local count: 268435456]:
  _4 = (double) f_8(D);
  _9 = __builtin_cos (_4);
  return _9;

}



;; Function s20 (s20, funcdef_no=19, decl_uid=3723, cgraph_uid=20, symbol_order=20)

double s20 (int i, double * a)
{
  double t;
  int n;
  long unsigned int _1;
  long unsigned int _2;
  double * _3;
  double _4;
  double _5;
  double _6;
  double _11;

  <bb 2> [local count: 357878152]:

  <bb 3> [local count: 715863673]:
  # n_18 = PHI <n_15(3), 0(2)>
  t_12 = (double) i_10(D);
  _1 = (long unsigned int) n_18;
  _2 = _1 * 8;
  _3 = a_13(D) + _2;
  *_3 = t_12;
  n_15 = n_18 + 1;
  if (n_15 <= 1)
    goto <bb 3>; [66.67%]
  else
    goto <bb 4>; [33.33%]

  <bb 4> [local count: 357878152]:
  _4 = (double) i_10(D);
  _5 = __builtin_sin (_4);
  _6 = __builtin_cos (_4);
  _11 = _5 + _6;
  return _11;

}


