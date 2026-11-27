
;; Function head1 (head1, funcdef_no=0, decl_uid=4475, cgraph_uid=1, symbol_order=0)

void head1 ()
{
  unsigned char a[16];

  <bb 2> [local count: 1073741824]:
  __builtin_memset (&MEM <char> [(void *)&a + 1B], 0, 15);
  a[0] = 3;
  a[4] = 18;
  use (&a);
  a ={v} {CLOBBER(eos)};
  return;

}



;; Function tail1 (tail1, funcdef_no=1, decl_uid=4480, cgraph_uid=2, symbol_order=1)

void tail1 (int l, int r)
{
  unsigned char b[6];
  unsigned char _1;
  unsigned char _2;

  <bb 2> [local count: 1073741824]:
  __builtin_memset (&b, 0, 5);
  b[1] = 6;
  _1 = (unsigned char) l_6(D);
  b[3] = _1;
  _2 = (unsigned char) r_8(D);
  b[5] = _2;
  use (&b);
  b ={v} {CLOBBER(eos)};
  return;

}



;; Function aligned (aligned, funcdef_no=2, decl_uid=4485, cgraph_uid=3, symbol_order=2)

void aligned (unsigned int tag, unsigned int len)
{
  struct S s;

  <bb 2> [local count: 1073741824]:
  __builtin_memset (&MEM <char> [(void *)&s + 15B], 0, 17);
  s.sig[0] = 85;
  s.sig[1] = 83;
  s.sig[2] = 66;
  s.sig[3] = 67;
  s.tag = tag_7(D);
  s.len = len_9(D);
  s.flags = 128;
  s.lun = 1;
  s.cblen = 6;
  use (&s);
  s ={v} {CLOBBER(eos)};
  return;

}



;; Function round2 (round2, funcdef_no=3, decl_uid=4489, cgraph_uid=4, symbol_order=3)

void round2 ()
{
  unsigned int u[4];

  <bb 2> [local count: 1073741824]:
  __builtin_memset (&MEM <char> [(void *)&u + 2B], 0, 14);
  MEM[(unsigned char *)&u] = 1;
  MEM[(unsigned char *)&u + 1B] = 2;
  use (&u);
  u ={v} {CLOBBER(eos)};
  return;

}



;; Function round1 (round1, funcdef_no=4, decl_uid=4493, cgraph_uid=5, symbol_order=4)

void round1 ()
{
  unsigned int u[4];

  <bb 2> [local count: 1073741824]:
  __builtin_memset (&u, 0, 16);
  MEM[(unsigned char *)&u] = 1;
  use (&u);
  u ={v} {CLOBBER(eos)};
  return;

}



;; Function copy (copy, funcdef_no=5, decl_uid=4497, cgraph_uid=6, symbol_order=5)

void copy (const char * src)
{
  char d[12];

  <bb 2> [local count: 1073741824]:
  MEM <unsigned char[12]> [(char * {ref-all})&d] = MEM <unsigned char[12]> [(char * {ref-all})src_2(D)];
  d[0] = 120;
  d[11] = 121;
  use (&d);
  d ={v} {CLOBBER(eos)};
  return;

}



;; Function copy2 (copy2, funcdef_no=6, decl_uid=4501, cgraph_uid=7, symbol_order=6)

void copy2 (const char * src)
{
  char d[16];
  const char * _8;

  <bb 2> [local count: 1073741824]:
  _8 = src_2(D) + 1;
  __builtin_memcpy (&MEM <char> [(void *)&d + 1B], _8, 10);
  d[0] = 120;
  d[11] = 121;
  use (&d);
  d ={v} {CLOBBER(eos)};
  return;

}



;; Function dead (dead, funcdef_no=7, decl_uid=4505, cgraph_uid=8, symbol_order=7)

void dead (int n)
{
  char e[8];

  <bb 2> [local count: 1073741824]:
  __builtin_memset (&e, 2, 8);
  use (&e);
  e ={v} {CLOBBER(eos)};
  return;

}



;; Function viaptr (viaptr, funcdef_no=8, decl_uid=4509, cgraph_uid=9, symbol_order=8)

void viaptr (char * p)
{
  char * _6;

  <bb 2> [local count: 1073741824]:
  _6 = p_2(D) + 1;
  __builtin_memset (_6, 0, 7);
  *p_2(D) = 1;
  use (p_2(D));
  return;

}


