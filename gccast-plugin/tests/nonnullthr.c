/* Ranger nonnull inference from call attributes (gimple_infer_range,
   get_nonnull_args).  A pointer passed to a nonnull argument is nonzero on
   exit of the calling block, so the backward threader resolves a later
   null test on the path through the call.  strl: strlen is a builtin with
   the nonnull attribute; the call statement must carry the function type
   (gimple_call_fntype), not the pointer type.  pos: nonnull (2) marks only
   the second argument, so the test of the first one stays.  all: nonnull
   without positions marks every pointer argument.  */
extern unsigned long strlen (const char *);
extern void sink (const char *);
extern void put2 (const char *, const char *) __attribute__ ((nonnull (2)));
extern void putall (const char *, const char *) __attribute__ ((nonnull));

int strl (char *t, int k)
{
  unsigned long n = 0;
  if (k)
    n = strlen (t);
  if (t == 0)
    return -1;
  sink (t);
  return (int) n;
}

int pos (char *a, char *b, int k)
{
  if (k)
    put2 (a, b);
  if (a == 0)
    return -2;
  if (b == 0)
    return -1;
  sink (a);
  return 0;
}

int all (char *a, char *b, int k)
{
  if (k)
    putall (a, b);
  if (a == 0)
    return -1;
  if (b == 0)
    return -2;
  sink (b);
  return 0;
}
