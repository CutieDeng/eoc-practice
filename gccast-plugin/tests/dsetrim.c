/* DSE byte tracking: partially dead memset / memcpy calls are trimmed */
extern void use (void *);
extern void use2 (void *, void *);
struct S { char sig[4]; unsigned tag; unsigned len; unsigned char flags; unsigned char lun; unsigned char cblen; unsigned char cb[16]; };

/* head byte killed: &MEM <char> [&a + 1B], 15 */
void
head1 (void)
{
  unsigned char a[16];
  __builtin_memset (a, 0, 16);
  a[0] = 3;
  a[4] = 18;
  use (a);
}

/* tail byte killed: length 5 */
void
tail1 (int l, int r)
{
  unsigned char b[6];
  __builtin_memset (b, 0, 6);
  b[1] = 6;
  b[3] = l;
  b[5] = r;
  use (b);
}

/* 32-bit aligned record, the first 15 bytes killed */
void
aligned (unsigned tag, unsigned len)
{
  struct S s;
  __builtin_memset (&s, 0, sizeof s);
  s.sig[0] = 'U';
  s.sig[1] = 'S';
  s.sig[2] = 'B';
  s.sig[3] = 'C';
  s.tag = tag;
  s.len = len;
  s.flags = 0x80;
  s.lun = 1;
  s.cblen = 6;
  use (&s);
}

/* head rounding: 32-bit aligned, the first two bytes killed */
void
round2 (void)
{
  unsigned u[4];
  __builtin_memset (u, 0, sizeof u);
  ((unsigned char *) u)[0] = 1;
  ((unsigned char *) u)[1] = 2;
  use (u);
}

/* head rounding cancels the trim: only byte 0 of a 32-bit aligned
   object is dead */
void
round1 (void)
{
  unsigned u[4];
  __builtin_memset (u, 0, sizeof u);
  ((unsigned char *) u)[0] = 1;
  use (u);
}

/* memcpy head and tail */
void
copy (const char *src)
{
  char d[12];
  __builtin_memcpy (d, src, 12);
  d[0] = 'x';
  d[11] = 'y';
  use (d);
}

/* memcpy into part of the object stays a call: head and tail trimmed,
   the source pointer advanced in a new statement */
void
copy2 (const char *src)
{
  char d[16];
  __builtin_memcpy (d, src, 12);
  d[0] = 'x';
  d[11] = 'y';
  use (d);
}

/* a fully dead memset and one of length zero */
void
dead (int n)
{
  char e[8];
  __builtin_memset (e, 1, 8);
  __builtin_memset (e, 2, 8);
  __builtin_memset (e, 3, 0);
  use (e);
}

/* a store through a pointer: the bytes of *p are tracked */
void
viaptr (char *p)
{
  __builtin_memset (p, 0, 8);
  p[0] = 1;
  use (p);
}
