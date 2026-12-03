
;; Function y1 (y1, funcdef_no=0, decl_uid=4466, cgraph_uid=1, symbol_order=0)

void y1 (unsigned int x)
{
  short unsigned int s;
  unsigned char c;

  c = (unsigned char) x;
  s = (short unsigned int) x;
  _1 = (long int) c;
  h (_1);
  _2 = (long int) s;
  h (_2);
  if (s <= 9) goto <D.4506>; else goto <D.4507>;
  <D.4506>:
  h (1);
  if (c > 20) goto <D.4508>; else goto <D.4509>;
  <D.4508>:
  g1 ();
  <D.4509>:
  <D.4507>:
  return;
}



;; Function y2 (y2, funcdef_no=1, decl_uid=4471, cgraph_uid=2, symbol_order=1)

void y2 (unsigned int x)
{
  unsigned int m;
  unsigned char c;

  c = (unsigned char) x;
  m = x & 255;
  _1 = (long int) c;
  h (_1);
  _2 = (long int) m;
  h (_2);
  if (m <= 9) goto <D.4510>; else goto <D.4511>;
  <D.4510>:
  h (1);
  if (c > 20) goto <D.4512>; else goto <D.4513>;
  <D.4512>:
  g1 ();
  <D.4513>:
  <D.4511>:
  return;
}



;; Function y3 (y3, funcdef_no=2, decl_uid=4477, cgraph_uid=3, symbol_order=2)

void y3 (unsigned int x, int k)
{
  short unsigned int s;
  unsigned char c;

  c = (unsigned char) x;
  s = (short unsigned int) x;
  _1 = (long int) c;
  h (_1);
  _2 = (long int) s;
  h (_2);
  if (s <= 9) goto <D.4514>; else goto <D.4515>;
  <D.4514>:
  if (k != 0) goto <D.4516>; else goto <D.4517>;
  <D.4516>:
  h (1);
  goto <D.4518>;
  <D.4517>:
  h (2);
  <D.4518>:
  if (c > 20) goto <D.4519>; else goto <D.4520>;
  <D.4519>:
  g1 ();
  <D.4520>:
  <D.4515>:
  return;
}



;; Function z1 (z1, funcdef_no=3, decl_uid=4482, cgraph_uid=4, symbol_order=3)

void z1 (unsigned int x)
{
  unsigned int m;
  unsigned char c;

  c = (unsigned char) x;
  m = x & 65535;
  _1 = (long int) c;
  h (_1);
  _2 = (long int) m;
  h (_2);
  if (m <= 9) goto <D.4521>; else goto <D.4522>;
  <D.4521>:
  h (1);
  if (c > 20) goto <D.4523>; else goto <D.4524>;
  <D.4523>:
  g1 ();
  <D.4524>:
  <D.4522>:
  return;
}



;; Function z2 (z2, funcdef_no=4, decl_uid=4487, cgraph_uid=5, symbol_order=4)

void z2 (long unsigned int x)
{
  unsigned int u;
  unsigned char c;

  c = (unsigned char) x;
  u = (unsigned int) x;
  _1 = (long int) c;
  h (_1);
  _2 = (long int) u;
  h (_2);
  if (u <= 9) goto <D.4525>; else goto <D.4526>;
  <D.4525>:
  h (1);
  if (c > 20) goto <D.4527>; else goto <D.4528>;
  <D.4527>:
  g1 ();
  <D.4528>:
  <D.4526>:
  return;
}



;; Function z4 (z4, funcdef_no=5, decl_uid=4492, cgraph_uid=6, symbol_order=5)

void z4 (unsigned int x)
{
  unsigned char c;

  c = (unsigned char) x;
  _1 = (long int) c;
  h (_1);
  if (c <= 9) goto <D.4529>; else goto <D.4530>;
  <D.4529>:
  h (1);
  if (x > 300) goto <D.4531>; else goto <D.4532>;
  <D.4531>:
  g1 ();
  <D.4532>:
  <D.4530>:
  return;
}



;; Function z5 (z5, funcdef_no=6, decl_uid=4496, cgraph_uid=7, symbol_order=6)

void z5 (unsigned int x)
{
  unsigned int m;
  unsigned char c;

  c = (unsigned char) x;
  m = x & 127;
  _1 = (long int) c;
  h (_1);
  _2 = (long int) m;
  h (_2);
  if (m <= 9) goto <D.4533>; else goto <D.4534>;
  <D.4533>:
  h (1);
  if (c > 200) goto <D.4535>; else goto <D.4536>;
  <D.4535>:
  g1 ();
  <D.4536>:
  <D.4534>:
  return;
}



;; Function z3 (z3, funcdef_no=7, decl_uid=4501, cgraph_uid=8, symbol_order=7)

void z3 (int i)
{
  signed char c;
  long int l;

  l = (long int) i;
  c = (signed char) i;
  h (l);
  _1 = (long int) c;
  h (_1);
  if (l >= 0) goto <D.4537>; else goto <D.4538>;
  <D.4537>:
  if (l <= 9) goto <D.4539>; else goto <D.4540>;
  <D.4539>:
  h (1);
  if (c > 20) goto <D.4541>; else goto <D.4542>;
  <D.4541>:
  g1 ();
  <D.4542>:
  <D.4540>:
  <D.4538>:
  return;
}


