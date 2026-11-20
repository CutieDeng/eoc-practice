/* pass_adjust_alignment raises the DECL_ALIGN of automatic locals to
   LOCAL_ALIGNMENT (aarch64: an array, union or record type aligned below
   64 bits gets 64), and CCP's get_value_from_alignment reads DECL_ALIGN:
   the low three bits of such an address are known zero.  A char scalar
   keeps its 1-byte alignment */
extern void use (void *);
extern void sink (unsigned long);

void arr (void)
{
  unsigned char a[16];
  use (a);
  sink ((unsigned long) a & 7);
  sink ((unsigned long) &a[3] & 7);
}

struct S { char c[3]; };
void rec (void)
{
  struct S s;
  use (&s);
  sink ((unsigned long) &s & 7);
}

union U { char c; short h; };
void uni (void)
{
  union U u;
  use (&u);
  sink ((unsigned long) &u & 7);
}

void scalar (void)
{
  char c;
  use (&c);
  sink ((unsigned long) &c & 7);
}
