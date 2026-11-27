/* __memcpy_chk with a variable length folds to memcpy when the length's
   global range (exported by dom2) is at most the object size */
extern void use (void *);
static const unsigned char lens[256] = { [3] = 6, [0x12] = 6, [0x25] = 10, [0x28] = 10 };
struct cbw { char sig[4]; unsigned tag; unsigned len; unsigned char flags; unsigned char lun; unsigned char cblen; unsigned char cb[16]; };

int
f (unsigned char *cdb)
{
  struct cbw c;
  unsigned char n = lens[cdb[0]];
  if (n == 0 || n > sizeof c.cb)
    return -1;
  __builtin_memset (&c, 0, sizeof c);
  c.cblen = n;
  __builtin___memcpy_chk (c.cb, cdb, n, __builtin_object_size (c.cb, 0));
  use (&c);
  return 0;
}

/* the length's maximum equals the object size: still folded (not strict) */
int
g (unsigned char *cdb)
{
  struct cbw c;
  unsigned char n = lens[cdb[0]];
  if (n == 0 || n > 17)
    return -1;
  __builtin_memset (&c, 0, sizeof c);
  __builtin___memcpy_chk (c.cb, cdb, n, __builtin_object_size (c.cb, 0));
  use (&c);
  return 0;
}

/* the length may exceed the object size: the check stays */
int
h (unsigned char *cdb)
{
  struct cbw c;
  unsigned char n = lens[cdb[0]];
  if (n == 0 || n > 20)
    return -1;
  __builtin_memset (&c, 0, sizeof c);
  __builtin___memcpy_chk (c.cb, cdb, n, __builtin_object_size (c.cb, 0));
  use (&c);
  return 0;
}
