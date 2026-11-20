
;; Function run (run, funcdef_no=2, decl_uid=4089, cgraph_uid=3, symbol_order=2)

int run (struct Fr * f, void * md5, int planar, int channels, int n)
{
  int b;
  int plane_size;
  unsigned char cs[16];
  int i;
  int j;
  int k;
  int _15;
  int _17;
  int _18;
  int iftmp.1_19;
  unsigned char * * _21;
  long unsigned int _23;
  long unsigned int _24;
  unsigned char * * _25;
  unsigned char * _26;
  long unsigned int _27;
  struct FILE * __stdoutp.2_28;
  struct FILE * __stdoutp.3_29;
  unsigned char _31;
  int _32;
  struct FILE * __stdoutp.4_34;
  int iftmp.0_36;
  struct FILE * __stdoutp.5_37;

  <bb 2> [local count: 114863530]:
  if (n_7(D) > 0)
    goto <bb 3>; [94.50%]
  else
    goto <bb 12>; [5.50%]

  <bb 3> [local count: 1014685995]:
  # k_49 = PHI <k_14(11), 0(2)>
  if (planar_10(D) != 0)
    goto <bb 5>; [50.00%]
  else
    goto <bb 4>; [50.00%]

  <bb 4> [local count: 507342997]:

  <bb 5> [local count: 1014685995]:
  # iftmp.0_36 = PHI <channels_11(D)(3), 1(4)>
  _15 = f_8(D)->format;
  b_16 = bps (_15);
  _17 = f_8(D)->nb;
  _18 = b_16 * _17;
  if (planar_10(D) == 0)
    goto <bb 7>; [50.00%]
  else
    goto <bb 6>; [50.00%]

  <bb 6> [local count: 507342997]:

  <bb 7> [local count: 1014685995]:
  # iftmp.1_19 = PHI <channels_11(D)(5), 1(6)>
  plane_size_20 = _18 * iftmp.1_19;
  if (iftmp.0_36 > 0)
    goto <bb 8>; [89.00%]
  else
    goto <bb 11>; [11.00%]

  <bb 8> [local count: 8209731948]:
  # i_52 = PHI <i_35(10), 0(7)>
  md5_init (md5_9(D));
  _21 = f_8(D)->ext;
  _23 = (long unsigned int) i_52;
  _24 = _23 * 8;
  _25 = _21 + _24;
  _26 = *_25;
  _27 = (long unsigned int) plane_size_20;
  md5_sum (&cs, _26, _27);
  __stdoutp.2_28 = __stdoutp;
  __builtin_fwrite ("plane: 0x", 1, 9, __stdoutp.2_28);

  <bb 9> [local count: 131411567010]:
  # j_53 = PHI <j_33(9), 0(8)>
  __stdoutp.3_29 = __stdoutp;
  _31 = cs[j_53];
  _32 = (int) _31;
  fprintf (__stdoutp.3_29, "%02X", _32);
  j_33 = j_53 + 1;
  if (j_33 <= 15)
    goto <bb 9>; [94.12%]
  else
    goto <bb 10>; [5.88%]

  <bb 10> [local count: 8209731948]:
  __stdoutp.4_34 = __stdoutp;
  fputc (10, __stdoutp.4_34);
  i_35 = i_52 + 1;
  if (i_35 < iftmp.0_36)
    goto <bb 8>; [89.00%]
  else
    goto <bb 11>; [11.00%]

  <bb 11> [local count: 1014685995]:
  __stdoutp.5_37 = __stdoutp;
  fputc (10, __stdoutp.5_37);
  cs ={v} {CLOBBER(eol)};
  k_14 = k_49 + 1;
  if (n_7(D) > k_14)
    goto <bb 3>; [94.50%]
  else
    goto <bb 12>; [5.50%]

  <bb 12> [local count: 114863530]:
  return 0;

}


