
;; Function process (process, funcdef_no=1, decl_uid=4068, cgraph_uid=2, symbol_order=1)

int process (struct Fr * f, void * md5, int planar, int channels)
{
  int j;
  int i;
  unsigned char cs[16];
  int plane_size;
  int b;
  int planes;
  int D.4106;
  int iftmp.1;
  int iftmp.0;

  if (planar != 0) goto <D.4099>; else goto <D.4100>;
  <D.4099>:
  iftmp.0 = channels;
  goto <D.4101>;
  <D.4100>:
  iftmp.0 = 1;
  <D.4101>:
  planes = iftmp.0;
  _1 = f->format;
  b = bps (_1);
  _2 = f->nb;
  _3 = b * _2;
  if (planar == 0) goto <D.4103>; else goto <D.4104>;
  <D.4103>:
  iftmp.1 = channels;
  goto <D.4105>;
  <D.4104>:
  iftmp.1 = 1;
  <D.4105>:
  plane_size = iftmp.1 * _3;
  i = 0;
  goto <D.4083>;
  <D.4082>:
  md5_init (md5);
  _4 = f->ext;
  _5 = (long unsigned int) i;
  _6 = _5 * 8;
  _7 = _4 + _6;
  _8 = *_7;
  _9 = (long unsigned int) plane_size;
  md5_sum (&cs, _8, _9);
  __stdoutp.2_10 = __stdoutp;
  __builtin_fwrite ("plane: 0x", 1, 9, __stdoutp.2_10);
  j = 0;
  goto <D.4081>;
  <D.4080>:
  __stdoutp.3_11 = __stdoutp;
  _12 = cs[j];
  _13 = (int) _12;
  fprintf (__stdoutp.3_11, "%02X", _13);
  j = j + 1;
  <D.4081>:
  if (j <= 15) goto <D.4080>; else goto <D.4078>;
  <D.4078>:
  __stdoutp.4_14 = __stdoutp;
  fputc (10, __stdoutp.4_14);
  i = i + 1;
  <D.4083>:
  if (i < planes) goto <D.4082>; else goto <D.4076>;
  <D.4076>:
  __stdoutp.5_15 = __stdoutp;
  fputc (10, __stdoutp.5_15);
  D.4106 = 0;
  goto <D.4108>;
  <D.4108>:
  cs = {CLOBBER(eol)};
  goto <D.4107>;
  <D.4107>:
  return D.4106;
}



;; Function run (run, funcdef_no=2, decl_uid=4089, cgraph_uid=3, symbol_order=2)

int run (struct Fr * f, void * md5, int planar, int channels, int n)
{
  int k;
  int err;
  int D.4111;

  err = 0;
  k = 0;
  goto <D.4096>;
  <D.4095>:
  err = process (f, md5, planar, channels);
  if (err < 0) goto <D.4109>; else goto <D.4110>;
  <D.4109>:
  goto <D.4093>;
  <D.4110>:
  k = k + 1;
  <D.4096>:
  if (k < n) goto <D.4095>; else goto <D.4093>;
  <D.4093>:
  D.4111 = err;
  goto <D.4112>;
  <D.4112>:
  return D.4111;
}


