/* match.pd PR70920: (cmp (convert @0) INTEGER_CST@1) for eq / ne with one
   of @0 and @1 a pointer and the other integral of the same precision
   becomes (cmp @0 (convert @1)).  first: list = (char **) (long) int;
   list != 0B -> _2 != 0 (long), then the widened comparison rule gives
   the int call result != 0.  same: (char *) long == 0B -> long == 0.
   narrow: the second step stops at a narrowing conversion.  */
extern int get_handle (void);
extern long get_word (void);
extern void use (char *);

int first (void)
{
  char **list = (char **) (long) get_handle ();
  if (list)
    {
      use (list[0]);
      use (list[1]);
      return 2;
    }
  return 0;
}

int same (void)
{
  char *p = (char *) get_word ();
  if (p == 0)
    return -1;
  use (p);
  return 0;
}

int narrow (void)
{
  char *p = (char *) (long) (short) get_handle ();
  if (p != 0)
    use (p);
  return 0;
}

/* An int converted straight to a pointer: the C front end widens it to
   the pointer-sized integer first (convert_to_pointer), so the rule
   applies as in first.  */
int direct (void)
{
  char *q = (char *) get_handle ();
  if (q != 0)
    use (q);
  return 0;
}
