
;; Function main_like (main_like, funcdef_no=2, decl_uid=3635, cgraph_uid=3, symbol_order=2)

int main_like ()
{
  struct fmt * fmt;
  int encode_audio;
  int encode_video;
  int have_audio;
  int have_video;
  int D.3666;

  have_video = 0;
  have_audio = 0;
  encode_video = 0;
  encode_audio = 0;
  fmt = get_fmt ();
  _1 = fmt->vcodec;
  if (_1 != 0) goto <D.3643>; else goto <D.3644>;
  <D.3643>:
  _2 = fmt->vcodec;
  add_stream (_2);
  have_video = 1;
  encode_video = 1;
  <D.3644>:
  _3 = fmt->acodec;
  if (_3 != 0) goto <D.3645>; else goto <D.3646>;
  <D.3645>:
  _4 = fmt->acodec;
  add_stream (_4);
  have_audio = 1;
  encode_audio = 1;
  <D.3646>:
  if (have_video != 0) goto <D.3647>; else goto <D.3648>;
  <D.3647>:
  open_video ();
  <D.3648>:
  if (have_audio != 0) goto <D.3649>; else goto <D.3650>;
  <D.3649>:
  open_audio ();
  <D.3650>:
  dump ();
  if (encode_video != 0) goto <D.3654>; else goto <D.3651>;
  <D.3654>:
  if (encode_audio == 0) goto <D.3652>; else goto <D.3655>;
  <D.3655>:
  _5 = cmp_ts ();
  if (_5 <= 0) goto <D.3652>; else goto <D.3651>;
  <D.3652>:
  _6 = write_v ();
  _7 = _6 == 0;
  encode_video = (int) _7;
  goto <D.3653>;
  <D.3651>:
  if (encode_audio != 0) goto <D.3656>; else goto <D.3657>;
  <D.3656>:
  _8 = write_a ();
  _9 = _8 == 0;
  encode_audio = (int) _9;
  <D.3657>:
  <D.3653>:
  _10 = encode_video | encode_audio;
  if (_10 != 0) goto <D.3658>; else goto <D.3659>;
  <D.3658>:
  dump ();
  <D.3659>:
  trailer ();
  if (have_video != 0) goto <D.3660>; else goto <D.3661>;
  <D.3660>:
  close_s (1);
  <D.3661>:
  if (have_audio != 0) goto <D.3662>; else goto <D.3663>;
  <D.3662>:
  close_s (2);
  <D.3663>:
  _11 = fmt->flags;
  _12 = _11 & 1;
  if (_12 == 0) goto <D.3664>; else goto <D.3665>;
  <D.3664>:
  close_s (3);
  <D.3665>:
  D.3666 = 0;
  goto <D.3667>;
  <D.3667>:
  return D.3666;
}



;; Function open_video (open_video, funcdef_no=0, decl_uid=3629, cgraph_uid=1, symbol_order=0)

void open_video ()
{
  _1 = open_codec (1);
  if (_1 < 0) goto <D.3668>; else goto <D.3669>;
  <D.3668>:
  die ("video");
  <D.3669>:
  _2 = open_codec (3);
  if (_2 < 0) goto <D.3670>; else goto <D.3671>;
  <D.3670>:
  die ("frame");
  <D.3671>:
  return;
}



;; Function open_audio (open_audio, funcdef_no=1, decl_uid=3632, cgraph_uid=2, symbol_order=1)

void open_audio ()
{
  _1 = open_codec (2);
  if (_1 < 0) goto <D.3672>; else goto <D.3673>;
  <D.3672>:
  die ("audio");
  <D.3673>:
  _2 = open_codec (4);
  if (_2 < 0) goto <D.3674>; else goto <D.3675>;
  <D.3674>:
  die ("resampler");
  <D.3675>:
  return;
}


