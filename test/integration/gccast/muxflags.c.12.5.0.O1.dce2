
;; Function main_like (main_like, funcdef_no=2, decl_uid=3635, cgraph_uid=3, symbol_order=2)

int main_like ()
{
  struct fmt * fmt;
  int encode_audio;
  int encode_video;
  int have_audio;
  int have_video;
  int _1;
  int _2;
  int _3;
  int _4;
  _Bool _5;
  int _6;
  _Bool _7;
  int _8;
  int _9;
  int _10;
  int _44;
  int _45;
  int _46;
  int _47;

  <bb 2> [local count: 1073741824]:
  fmt_28 = get_fmt ();
  _1 = fmt_28->vcodec;
  if (_1 != 0)
    goto <bb 3>; [33.00%]
  else
    goto <bb 4>; [67.00%]

  <bb 3> [local count: 354334800]:
  add_stream (_1);

  <bb 4> [local count: 1073741824]:
  # have_video_11 = PHI <0(2), 1(3)>
  _2 = fmt_28->acodec;
  if (_2 != 0)
    goto <bb 5>; [33.00%]
  else
    goto <bb 6>; [67.00%]

  <bb 5> [local count: 354334800]:
  add_stream (_2);

  <bb 6> [local count: 1073741824]:
  # have_audio_12 = PHI <0(4), 1(5)>
  if (have_video_11 != 0)
    goto <bb 7>; [33.00%]
  else
    goto <bb 11>; [67.00%]

  <bb 7> [local count: 354334800]:
  _44 = open_codec (1);
  if (_44 < 0)
    goto <bb 8>; [0.04%]
  else
    goto <bb 9>; [99.96%]

  <bb 8> [local count: 141734]:
  die ("video");

  <bb 9> [local count: 354193067]:
  _45 = open_codec (3);
  if (_45 < 0)
    goto <bb 10>; [0.04%]
  else
    goto <bb 11>; [99.96%]

  <bb 10> [local count: 141677]:
  die ("frame");

  <bb 11> [local count: 1073458415]:
  if (have_audio_12 != 0)
    goto <bb 12>; [33.00%]
  else
    goto <bb 16>; [67.00%]

  <bb 12> [local count: 354241275]:
  _46 = open_codec (2);
  if (_46 < 0)
    goto <bb 13>; [0.04%]
  else
    goto <bb 14>; [99.96%]

  <bb 13> [local count: 141696]:
  die ("audio");

  <bb 14> [local count: 354099578]:
  _47 = open_codec (4);
  if (_47 < 0)
    goto <bb 15>; [0.04%]
  else
    goto <bb 16>; [99.96%]

  <bb 15> [local count: 141640]:
  die ("resampler");

  <bb 16> [local count: 1073175079]:
  dump ();
  if (have_video_11 != 0)
    goto <bb 17>; [50.00%]
  else
    goto <bb 20>; [50.00%]

  <bb 17> [local count: 536587539]:
  if (have_audio_12 == 0)
    goto <bb 19>; [50.00%]
  else
    goto <bb 18>; [50.00%]

  <bb 18> [local count: 268293770]:
  _3 = cmp_ts ();
  if (_3 <= 0)
    goto <bb 19>; [41.00%]
  else
    goto <bb 20>; [59.00%]

  <bb 19> [local count: 378294214]:
  _4 = write_v ();
  _5 = _4 == 0;
  encode_video_36 = (int) _5;
  goto <bb 22>; [100.00%]

  <bb 20> [local count: 694880865]:
  if (have_audio_12 != 0)
    goto <bb 21>; [33.00%]
  else
    goto <bb 22>; [67.00%]

  <bb 21> [local count: 229310684]:
  _6 = write_a ();
  _7 = _6 == 0;
  encode_audio_38 = (int) _7;

  <bb 22> [local count: 1073175079]:
  # encode_video_13 = PHI <encode_video_36(19), have_video_11(20), have_video_11(21)>
  # encode_audio_14 = PHI <have_audio_12(19), have_audio_12(20), encode_audio_38(21)>
  _8 = encode_video_13 | encode_audio_14;
  if (_8 != 0)
    goto <bb 23>; [33.00%]
  else
    goto <bb 24>; [67.00%]

  <bb 23> [local count: 354147774]:
  dump ();

  <bb 24> [local count: 1073175079]:
  trailer ();
  if (have_video_11 != 0)
    goto <bb 25>; [33.00%]
  else
    goto <bb 26>; [67.00%]

  <bb 25> [local count: 354147774]:
  close_s (1);

  <bb 26> [local count: 1073175079]:
  if (have_audio_12 != 0)
    goto <bb 27>; [33.00%]
  else
    goto <bb 28>; [67.00%]

  <bb 27> [local count: 354147774]:
  close_s (2);

  <bb 28> [local count: 1073175079]:
  _9 = fmt_28->flags;
  _10 = _9 & 1;
  if (_10 == 0)
    goto <bb 29>; [33.00%]
  else
    goto <bb 30>; [67.00%]

  <bb 29> [local count: 354147774]:
  close_s (3);

  <bb 30> [local count: 1073175079]:
  return 0;

}


