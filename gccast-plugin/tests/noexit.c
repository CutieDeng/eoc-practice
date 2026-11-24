/* modref's find_always_executed_bbs (GCC >= 13): a function with no path
   from entry to exit (an endless loop left only through a noreturn call)
   takes the degenerate case, which returns entry's successor before the
   "Always executed bbbs" dump line; a function that returns prints it.  */
extern int get (void);
extern void put (int);
extern void stop (int) __attribute__ ((noreturn));

void serve (void)
{
  for (;;)
    {
      int c = get ();
      if (c < 0)
        stop (1);
      put (c);
    }
}

int once (int n)
{
  if (n > 0)
    put (n);
  return get ();
}
