
;; Function process (process, funcdef_no=1, decl_uid=4925, cgraph_uid=2, symbol_order=1)

int process (struct Fr * f, void * md5, int planar, int channels)
{
  int j;
  int i;
  unsigned char cs[16];
  int plane_size;
  int b;
  int planes;
  int D.4962;
  int iftmp.0;

  if (planar != 0) goto <D.4955>; else goto <D.4956>;
  <D.4955>:
  planes = channels;
  goto <D.4957>;
  <D.4956>:
  planes = 1;
  <D.4957>:
  _1 = f->format;
  b = bps (_1);
  _2 = f->nb;
  _3 = b * _2;
  if (planar == 0) goto <D.4959>; else goto <D.4960>;
  <D.4959>:
  iftmp.0 = channels;
  goto <D.4961>;
  <D.4960>:
  iftmp.0 = 1;
  <D.4961>:
  plane_size = iftmp.0 * _3;
  i = 0;
  goto <D.4940>;
  <D.4939>:
  md5_init (md5);
  _4 = f->ext;
  _5 = (long unsigned int) i;
  _6 = _5 * 8;
  _7 = _4 + _6;
  _8 = *_7;
  _9 = (long unsigned int) plane_size;
  md5_sum (&cs, _8, _9);
  __stdoutp.1_10 = __stdoutp;
  __builtin_fwrite ("plane: 0x", 1, 9, __stdoutp.1_10);
  j = 0;
  goto <D.4938>;
  <D.4937>:
  __stdoutp.2_11 = __stdoutp;
  _12 = cs[j];
  _13 = (int) _12;
  fprintf (__stdoutp.2_11, "%02X", _13);
  j = j + 1;
  <D.4938>:
  if (j <= 15) goto <D.4937>; else goto <D.4935>;
  <D.4935>:
  __stdoutp.3_14 = __stdoutp;
  fputc (10, __stdoutp.3_14);
  i = i + 1;
  <D.4940>:
  if (i < planes) goto <D.4939>; else goto <D.4933>;
  <D.4933>:
  __stdoutp.4_15 = __stdoutp;
  fputc (10, __stdoutp.4_15);
  D.4962 = 0;
  goto <D.4964>;
  <D.4964>:
  cs = {CLOBBER(eos)};
  goto <D.4963>;
  <D.4963>:
  return D.4962;
}



;; Function run (run, funcdef_no=2, decl_uid=4946, cgraph_uid=3, symbol_order=2)

int run (struct Fr * f, void * md5, int planar, int channels, int n)
{
  int k;
  int err;
  int D.4967;

  err = 0;
  k = 0;
  goto <D.4953>;
  <D.4952>:
  err = process (f, md5, planar, channels);
  if (err < 0) goto <D.4965>; else goto <D.4966>;
  <D.4965>:
  goto <D.4950>;
  <D.4966>:
  k = k + 1;
  <D.4953>:
  if (k < n) goto <D.4952>; else goto <D.4950>;
  <D.4950>:
  D.4967 = err;
  goto <D.4968>;
  <D.4968>:
  return D.4967;
}


