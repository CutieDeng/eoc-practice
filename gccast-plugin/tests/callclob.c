/* check_fnspec on the clobber side: a builtin whose fnspec does not write
   global memory clobbers only what its pointer arguments point to, and
   errno when it may set it */
extern int get (void);
extern void take (int *);
extern int printf (const char *, ...);
extern void *calloc (unsigned long, unsigned long);
extern void *malloc (unsigned long);
extern void use (void *);
extern int gi;
extern unsigned gu;

/* calloc ("mC") does not clobber an escaped local int: fre reuses it */
int
f (void)
{
  int size;
  size = get ();
  char *p = calloc (1, size);
  if (!p)
    return -1;
  printf ("%d\n", size);
  take (&size);
  use (p);
  return size;
}

/* memcpy ("1cO313") writes only its first argument */
int
g (const char *src, unsigned long n)
{
  int x, y;
  char buf[8];
  x = get ();
  take (&x);
  y = x;
  __builtin_memcpy (buf, src, n);
  printf ("%d %d %s\n", y, x, buf);
  return 0;
}

/* malloc may set errno: an external signed int may be errno */
int
h (void)
{
  gi = 1;
  void *p = malloc (4);
  int r = gi;
  use (p);
  return r;
}

/* an unsigned external is not errno */
unsigned
k (void)
{
  gu = 1;
  void *p = malloc (4);
  unsigned r = gu;
  use (p);
  return r;
}

/* memory behind a pointer may be errno */
int
m (int *q)
{
  *q = 1;
  void *p = malloc (4);
  int r = *q;
  use (p);
  return r;
}
