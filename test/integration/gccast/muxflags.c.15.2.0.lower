
;; Function open_video (open_video, funcdef_no=0, decl_uid=4486, cgraph_uid=1, symbol_order=0)

void open_video ()
{
  _1 = open_codec (1);
  if (_1 < 0) goto <D.4500>; else goto <D.4501>;
  <D.4500>:
  die ("video");
  <D.4501>:
  _2 = open_codec (3);
  if (_2 < 0) goto <D.4502>; else goto <D.4503>;
  <D.4502>:
  die ("frame");
  <D.4503>:
  return;
}



;; Function open_audio (open_audio, funcdef_no=1, decl_uid=4489, cgraph_uid=2, symbol_order=1)

void open_audio ()
{
  _1 = open_codec (2);
  if (_1 < 0) goto <D.4504>; else goto <D.4505>;
  <D.4504>:
  die ("audio");
  <D.4505>:
  _2 = open_codec (4);
  if (_2 < 0) goto <D.4506>; else goto <D.4507>;
  <D.4506>:
  die ("resampler");
  <D.4507>:
  return;
}



;; Function main_like (main_like, funcdef_no=2, decl_uid=4492, cgraph_uid=3, symbol_order=2)

int main_like ()
{
  struct fmt * fmt;
  int encode_audio;
  int encode_video;
  int have_audio;
  int have_video;
  int D.4531;

  have_video = 0;
  have_audio = 0;
  encode_video = 0;
  encode_audio = 0;
  fmt = get_fmt ();
  _1 = fmt->vcodec;
  if (_1 != 0) goto <D.4508>; else goto <D.4509>;
  <D.4508>:
  _2 = fmt->vcodec;
  add_stream (_2);
  have_video = 1;
  encode_video = 1;
  <D.4509>:
  _3 = fmt->acodec;
  if (_3 != 0) goto <D.4510>; else goto <D.4511>;
  <D.4510>:
  _4 = fmt->acodec;
  add_stream (_4);
  have_audio = 1;
  encode_audio = 1;
  <D.4511>:
  if (have_video != 0) goto <D.4512>; else goto <D.4513>;
  <D.4512>:
  open_video ();
  <D.4513>:
  if (have_audio != 0) goto <D.4514>; else goto <D.4515>;
  <D.4514>:
  open_audio ();
  <D.4515>:
  dump ();
  if (encode_video != 0) goto <D.4519>; else goto <D.4516>;
  <D.4519>:
  if (encode_audio == 0) goto <D.4517>; else goto <D.4520>;
  <D.4520>:
  _5 = cmp_ts ();
  if (_5 <= 0) goto <D.4517>; else goto <D.4516>;
  <D.4517>:
  _6 = write_v ();
  _7 = _6 == 0;
  encode_video = (int) _7;
  goto <D.4518>;
  <D.4516>:
  if (encode_audio != 0) goto <D.4521>; else goto <D.4522>;
  <D.4521>:
  _8 = write_a ();
  _9 = _8 == 0;
  encode_audio = (int) _9;
  <D.4522>:
  <D.4518>:
  _10 = encode_video | encode_audio;
  if (_10 != 0) goto <D.4523>; else goto <D.4524>;
  <D.4523>:
  dump ();
  <D.4524>:
  trailer ();
  if (have_video != 0) goto <D.4525>; else goto <D.4526>;
  <D.4525>:
  close_s (1);
  <D.4526>:
  if (have_audio != 0) goto <D.4527>; else goto <D.4528>;
  <D.4527>:
  close_s (2);
  <D.4528>:
  _11 = fmt->flags;
  _12 = _11 & 1;
  if (_12 == 0) goto <D.4529>; else goto <D.4530>;
  <D.4529>:
  close_s (3);
  <D.4530>:
  D.4531 = 0;
  goto <D.4532>;
  <D.4532>:
  return D.4531;
}


