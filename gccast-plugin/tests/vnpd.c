/* VN partial definitions (vn_reference_lookup_3 / push_partial_def,
   12.5 and 15.2 alike): stores that each cover part of a read are
   combined once their ranges cover it.  le16: two byte stores, a 16-bit
   read (libusb_cpu_to_le16 inlined with constants); skip: the
   non-constant byte store lies inside the range already covered when the
   walk reaches it and is ignored; neg: signed bytes read as a signed
   short; var: the newest store is not a constant, nothing is combined.  */
union u16 { unsigned char b[2]; unsigned short h; };
union u32 { unsigned char b[4]; unsigned short s[2]; int i; };
union s16 { signed char b[2]; short h; };

unsigned short le16 (void)
{
  union u16 t;
  t.b[1] = 0x12;
  t.b[0] = 0x34;
  return t.h;
}

int skip (unsigned char n)
{
  union u32 t;
  t.s[1] = 7;
  t.b[1] = n;
  t.s[0] = 0x0201;
  return t.i;
}

short neg (void)
{
  union s16 t;
  t.b[0] = -128;
  t.b[1] = -1;
  return t.h;
}

unsigned short var (unsigned char n)
{
  union u16 t;
  t.b[1] = 1;
  t.b[0] = n;
  return t.h;
}
